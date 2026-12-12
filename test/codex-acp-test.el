;;; codex-acp-test.el --- Codex protocol boundary regressions -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Load with installed packages and the package directory on `load-path', then run
;; `ert-run-tests-batch-and-exit'.  These offline tests exercise raw JSON
;; framing, decoding, dispatch and encoding without contacting a model.

;;; Code:

(require 'ert)
(require 'codex-acp)

(ert-deftest codex-acp-test-prompt-sample-uses-the-completed-turn ()
  (let* ((state (codex-acp--state-create :thread "chat" :turn "turn"))
         (client `((:codex-acp-state . ,state)))
         messages completed result)
    (setf (codex-acp--state-client state) client
          (codex-acp--state-prompt state) (cons (lambda (value) (setq completed value)) #'ert-fail))
    (cl-letf (((symbol-function 'codex-acp--write) (lambda (_state message) (push message messages)))
              ((symbol-function 'codex-acp--title-start) #'ignore))
      (should-not (codex-acp-request-prompt-suggestion client "chat" "turn" #'ert-fail #'ert-fail))
      (codex-acp--notification
       state "turn/completed" '((threadId . "chat") (turn . ((id . "turn") (status . "completed")))))
      (should (equal (map-elt completed 'stopReason) "end_turn"))
      (should (equal (map-nested-elt completed '(_meta codexTurnId)) "turn"))
      (should-not (codex-acp-request-prompt-suggestion client "other" "turn" #'ert-fail #'ert-fail))
      (dolist (case '(("turn" "{\"suggestion\":\" Run the tests \"}" "Run the tests")
                      ("old" "{\"suggestion\":\"Wrong turn\"}" nil)
                      ("turn" "{\"suggestion\":null}" nil)
                      ("turn" "{\"suggestion\":\"two\\nlines\"}" nil)
                      ("turn" "{" nil)))
        (pcase-let ((`(,source ,text ,expected) case))
          (setq result 'not-called)
          (should (functionp (codex-acp-request-prompt-suggestion
                              client "chat" (map-nested-elt completed '(_meta codexTurnId))
                              (lambda (value) (setq result value)) #'ert-fail)))
          (let* ((request (car messages)) (params (map-elt request 'params)))
            (should (equal (map-elt request 'method) "thread/sample"))
            (should (equal (map-elt params 'threadId) "chat"))
            (should (equal (map-elt params 'expectedTurnId) "turn"))
            (should-not (map-elt params 'model))
            (codex-acp--dispatch state `((id . ,(map-elt request 'id))
                                         (result . ((sourceTurnId . ,source) (text . ,text)))))
            (should (equal result expected)))))
      (should-not (codex-acp--state-pending state))
      (should-not (codex-acp--state-prompt state)))))

(ert-deftest codex-acp-test-prompt-sample-cancels-only-its-own-request ()
  (let* ((state (codex-acp--state-create :thread "chat"))
         (client `((:codex-acp-state . ,state)))
         messages)
    (setf (codex-acp--state-client state) client)
    (cl-letf (((symbol-function 'codex-acp--write) (lambda (_state message) (push message messages))))
      (let* ((cancel (codex-acp-request-prompt-suggestion client "chat" "turn" #'ert-fail #'ert-fail))
             (id (map-elt (car messages) 'id)))
        (funcall cancel)
        (funcall cancel)
        (should (equal (mapcar (lambda (message) (map-elt message 'method)) messages)
                       '("thread/sample/cancel" "thread/sample")))
        (should (equal (map-nested-elt (car messages) '(params requestId)) id))
        (codex-acp--dispatch state `((id . ,id) (result . ((sourceTurnId . "turn")))))
        (codex-acp--dispatch state `((id . ,(map-elt (car messages) 'id)) (result . nil)))
        (should-not (codex-acp--state-pending state))
        (should-not (codex-acp--state-closed state))))))

(ert-deftest codex-acp-test-agent-chat-runs-rename-and-skills ()
  (skip-unless (require 'agent-chat nil t))
  (let ((agent-chat-codex-local-backend 'emacs)
        (name "修订 @README.org")
        owner client methods)
    (save-window-excursion
      (unwind-protect
          (cl-letf (((symbol-function 'codex-acp-make-client)
                     (lambda (buffer &optional _scope)
                       (let* ((directory (buffer-local-value 'default-directory buffer))
                              (process (make-process :name "codex-acp-agent-chat-test"
                                                     :command '("cat") :connection-type 'pipe :noquery t))
                              (state (codex-acp--state-create :directory directory :process process)))
                         (setq client (acp-make-client :context-buffer buffer :command "cat"
                                                       :request-sender #'codex-acp--request))
                         (map-put! client :process process)
                         (map-put! client :command nil)
                         (push (cons :codex-acp-state state) client)
                         (setf (codex-acp--state-client state) client)
                         client)))
                    ((symbol-function 'agent-chat-quota--start) #'ignore)
                    ((symbol-function 'codex-acp--write) #'ignore)
                    ((symbol-function 'codex-acp--rpc)
                     (lambda (_state method params success &rest _)
                       (push method methods)
                       (funcall
                        success
                        (pcase method
                          ("initialize" nil)
                          ("thread/start" '((thread . ((id . "test-thread"))) (model . "test-model")))
                          ("model/list" '((data . [((model . "test-model") (displayName . "Test"))])))
                          ("skills/list"
                           '((data . (((skills . (((name . "chat-skill") (description . "Chat test skill")
                                                   (path . "/test/chat-skill/SKILL.md")))))))))
                          ("thread/name/set"
                           (should (equal params `((threadId . "test-thread") (name . ,name))))
                           nil)
                          (_ (ert-fail method)))))))
            (setq owner (agent-chat 'codex default-directory t))
            (with-current-buffer owner
              (should (eq (agent-chat--session-phase agent-chat--session) 'ready))
              (erase-buffer)
              (insert "/")
              (let ((names (nth 2 (agent-chat--complete-command))))
                (should (member "/rename" names))
                (should (member "/skills" names)))
              (erase-buffer)
              (insert "/skills")
              (agent-chat-submit)
              (insert (concat "/rename " name))
              (agent-chat-submit)
              (should (equal (agent-chat--session-title agent-chat--session) name))
              (should-not (agent-chat--session-busy agent-chat--session))
              (let ((history (agent-chat--state-history agent-chat--state)))
                (should (seq-some (lambda (entry)
                                    (string-search "Chat test skill" (or (plist-get entry :text) "")))
                                  history))
                (should (seq-some (lambda (entry)
                                    (equal "Session renamed." (plist-get entry :text)))
                                  history)))
              (should (equal (reverse methods)
                             '("initialize" "thread/start" "model/list" "skills/list" "thread/name/set")))))
        (when (buffer-live-p owner) (kill-buffer owner))
        (when-let* ((state (map-elt client :codex-acp-state)))
          (codex-acp--close state "Test complete"))))))

(ert-deftest codex-acp-test-compact-uses-a-turn-until-it-settles ()
  (dolist (outcome '(completed failed cancelled rejected))
    (let* ((state (codex-acp--state-create :thread "current"))
           (command '((:method . "session/prompt")
                      (:params . ((sessionId . "current")
                                  (prompt . [((type . "text") (text . " /compact  "))])))))
           (item '((threadId . "current") (turnId . "compact-turn")
                   (item . ((type . "contextCompaction") (id . "compact-item")))))
           (completed `((threadId . "current")
                        (turn . ((id . "compact-turn")
                                 (status . ,(if (eq outcome 'cancelled) "interrupted"
                                              (symbol-name outcome)))
                                 (error . ((message . "Compaction failed")))))))
           client sent updates settled)
      (setq client `((:codex-acp-state . ,state)
                     (:notification-handlers
                      . (,(lambda (event) (push (map-nested-elt event '(params update)) updates))))))
      (setf (codex-acp--state-client state) client)
      (cl-letf (((symbol-function 'codex-acp--write)
                 (lambda (_state message) (push message sent)))
                ((symbol-function 'codex-acp--title-start)
                 (lambda (_) (ert-fail "Compaction must not start automatic naming"))))
        (unwind-protect
            (progn
              (codex-acp--request
               :client client :request command
               :on-success (lambda (result) (push (map-elt result 'stopReason) settled))
               :on-failure (lambda (err) (push (map-elt err 'message) settled)))
              (let ((start (car sent)))
                (should (equal (map-elt start 'method) "thread/compact/start"))
                (should (equal (map-elt start 'params) '((threadId . "current"))))
                (should (codex-acp--state-prompt state))
                (if (eq outcome 'rejected)
                    (codex-acp--dispatch
                     state `((id . ,(map-elt start 'id)) (error . ((message . "Request rejected")))))
                  (codex-acp--dispatch
                   state `((id . ,(map-elt start 'id)) (result . nil)))
                  (should-not settled)
                  (codex-acp--request
                   :client client :request command :on-success #'ert-fail
                   :on-failure (lambda (err)
                                 (should (equal (map-elt err 'message) "Previous turn is still active"))))
                  (when (eq outcome 'cancelled) (codex-acp--interrupt state))
                  (codex-acp--notification state "item/started" item)
                  (cl-letf (((symbol-function 'codex-acp--process-live-p) (lambda (_) t)))
                    (should-not (codex-acp-steer-ready-p client)))
                  (when (eq outcome 'cancelled)
                    (let ((interrupt (car sent)))
                      (should (equal (map-elt interrupt 'method) "turn/interrupt"))
                      (should (equal (map-nested-elt interrupt '(params turnId)) "compact-turn"))
                      (codex-acp--dispatch state `((id . ,(map-elt interrupt 'id)) (result . nil)))))
                  (codex-acp--notification state "item/completed" item)
                  (should-not settled)
                  (codex-acp--notification state "turn/completed" completed)
                  (codex-acp--notification state "turn/completed" completed)))
              (should (equal settled
                             (list (pcase outcome
                                     ('completed "end_turn")
                                     ('failed "Compaction failed")
                                     ('cancelled "cancelled")
                                     ('rejected "Request rejected")))))
              (should (equal (mapcar (lambda (update) (map-nested-elt update '(content text))) updates)
                             (when (eq outcome 'completed) '("Context compacted."))))
              (should-not (codex-acp--state-prompt state))
              (should-not (codex-acp--state-turn state))
              (should-not (map-elt (codex-acp--state-client state) :codex-acp-command)))
          (codex-acp--close state "Test complete"))))))

(ert-deftest codex-acp-test-compact-recognizes-only-a-standalone-text-command ()
  (should (equal (codex-acp--prompt-command '(((type . "text") (text . "\n /COMPACT\t"))))
                 '("compact" . "")))
  (should-error (codex-acp--submit-prompt
                 nil '[((type . "text") (text . "/compact extra"))] #'ignore #'ignore)
                :type 'user-error)
  (should-not (codex-acp--prompt-command '[((type . "text") (text . "/compact-file"))]))
  (should-not (codex-acp--prompt-command '[((type . "text") (text . "Explain /compact"))]))
  (should-not (codex-acp--prompt-command
               '[((type . "text") (text . "/compact")) ((type . "image"))])))

(ert-deftest codex-acp-test-builtins-stay-in-the-skill-command-catalog ()
  (let ((state (codex-acp--state-create :thread "current")) commands)
    (cl-letf (((symbol-function 'codex-acp--update)
               (lambda (_state update)
                 (setq commands (mapcar (lambda (entry) (map-elt entry 'name))
                                         (map-elt update 'availableCommands))))))
      (codex-acp--publish-commands state)
      (should (equal commands '("compact" "rename" "skills")))
      (codex-acp--set-skills state '(((name . "example") (source . local))) nil)
      (should (equal commands '("compact" "rename" "skills" "$example")))
      (codex-acp--set-skills state nil nil)
      (should (equal commands '("compact" "rename" "skills"))))))

(ert-deftest codex-acp-test-rename-command-settles-on-the-metadata-reply ()
  (dolist (outcome '(saved rejected cancelled))
    (let* ((state (codex-acp--state-create :thread "current"))
           (client (list (cons :codex-acp-state state)))
           (name "整理 @README.org")
           request stop-reason failure)
      (setf (codex-acp--state-client state) client
            (codex-acp--title-name (codex-acp--title-state state)) "Original")
      (cl-letf (((symbol-function 'codex-acp--write)
                 (lambda (_state message) (setq request message))))
        (unwind-protect
            (progn
              (codex-acp--request
               :client client
               :request (acp-make-session-prompt-request
                         :session-id "current"
                         :prompt `[((type . "text") (text . ,(concat "/ReNaMe " name)))])
               :on-success (lambda (result) (setq stop-reason (map-elt result 'stopReason)))
               :on-failure (lambda (err) (setq failure (map-elt err 'message))))
              (should (equal (map-elt request 'method) "thread/name/set"))
              (should (equal (map-nested-elt request '(params name)) name))
              (codex-acp--turn-notification state "turn/completed"
                                           '((threadId . "current") (turn . ((status . "completed")))))
              (should-not stop-reason)
              (should (codex-acp--state-prompt state))
              (when (eq outcome 'cancelled)
                (codex-acp--send-notification
                 :client client :notification (acp-make-session-cancel-notification :session-id "current"))
                (should-not (codex-acp--state-cancel-timer state)))
              (codex-acp--dispatch state `((id . ,(map-elt request 'id))
                                           ,(if (eq outcome 'rejected)
                                                '(error . ((message . "Denied")))
                                              '(result . nil))))
              (should (equal failure (and (eq outcome 'rejected) "Denied")))
              (should (equal stop-reason (pcase outcome ('saved "end_turn") ('cancelled "cancelled"))))
              (should (equal (codex-acp--title-name (codex-acp--title-state state))
                             (if (eq outcome 'rejected) "Original" name)))
              (should-not (codex-acp--state-prompt state))
              (should-not (map-elt (codex-acp--state-client state) :codex-acp-command)))
          (codex-acp--close state "Test complete"))))))

(ert-deftest codex-acp-test-rename-and-skills-validate-command-arguments ()
  (let* ((state (codex-acp--state-create :thread "current"))
         (client (list (cons :codex-acp-state state)))
         text)
    (setf (codex-acp--state-client state) client)
    (cl-letf (((symbol-function 'codex-acp--write)
               (lambda (&rest _) (ert-fail "Invalid arguments must not reach Codex")))
              ((symbol-function 'codex-acp--command-message)
               (lambda (_state message) (setq text message))))
      (codex-acp--submit-prompt state '[((type . "text") (text . "/rename"))]
                                #'ignore #'ert-fail)
      (should (string-match-p "/rename <title>" text))
      (codex-acp--submit-prompt state '[((type . "text") (text . "/rename one\ntwo"))]
                                #'ert-fail
                                (lambda (err) (should (string-match-p "single line" (map-elt err 'message)))))
      (should-not (codex-acp--state-prompt state))
      (should-error (codex-acp--submit-prompt state '[((type . "text") (text . "/skills extra"))]
                                             #'ignore #'ignore)
                    :type 'user-error)
      (codex-acp--submit-prompt state '[((type . "text") (text . "/skills"))] #'ignore #'ert-fail)
      (should (equal text "No skills are currently available.")))))

(ert-deftest codex-acp-test-change-workspace-keeps-thread-and-rolls-back-on-failure ()
  (dolist (case '(saved fresh rejected))
    (let* ((origin (file-name-as-directory (file-truename temporary-file-directory)))
           (target (file-name-as-directory (file-truename default-directory)))
           (client (list (cons :codex-acp-execution 'native)
                         (cons :codex-acp-native-directory origin)
                         (cons :codex-acp-allowed-directories '("/previous-grant/"))))
           (state (codex-acp--state-create :directory origin :local-directory origin
                                           :thread "same" :client client))
           requests settled)
      (push (cons :codex-acp-state state) client)
      (setf (codex-acp--state-client state) client)
      (cl-letf (((symbol-function 'codex-acp--control-directory) (lambda (&rest _) "/new-control/"))
                ((symbol-function 'codex-acp--refresh-skills) #'ignore)
                ((symbol-function 'codex-acp--rpc)
                 (lambda (_state method params success failure &rest _)
                   (push method requests)
                   (should (equal (map-elt params 'threadId) "same"))
                   (pcase method
                     ("thread/read"
                      (funcall success `((thread . ((id . "same")
                                                     (path . ,(unless (eq case 'fresh)
                                                                (locate-library "codex-acp"))))))))
                     ("thread/inject_items" (funcall success nil))
                     ("thread/unsubscribe" (funcall success '((status . "unsubscribed"))))
                     ("thread/resume"
                      (let ((directory (map-elt params 'cwd)))
                        (should (eq (map-elt params 'excludeTurns) t))
                        (if (and (eq case 'rejected) (equal directory target))
                            (funcall failure '((message . "Denied")))
                          (funcall success `((cwd . ,directory) (thread . ((id . "same"))))))))))))
        (codex-acp-change-workspace client target
                                    (lambda () (setq settled 'ok))
                                    (lambda (err) (setq settled (map-elt err 'message)))))
      (should-not (map-elt client :codex-acp-moving-workspace))
      (should (equal (codex-acp--state-thread state) "same"))
      (should (equal (reverse requests)
                     (append '("thread/read") (when (eq case 'fresh) '("thread/inject_items"))
                             '("thread/unsubscribe" "thread/resume")
                             (when (eq case 'rejected) '("thread/unsubscribe" "thread/resume")))))
      (if (eq case 'rejected)
          (progn
            (should (equal settled "Denied"))
            (should (equal (codex-acp--state-directory state) origin))
            (should (map-elt client :codex-acp-allowed-directories)))
        (should (eq settled 'ok))
        (should (equal (codex-acp--state-directory state) target))
        (should (equal (codex-acp--native-directory state) target))
        (should-not (map-elt client :codex-acp-allowed-directories))))))

(ert-deftest codex-acp-test-cancel-before-turn-start-sends-one-interrupt ()
  (dolist (notification-first '(nil t))
    (let* ((state (codex-acp--state-create :thread "thread"))
           (turn '((id . "turn")))
           (started `((threadId . "thread") (turn . ,turn)))
           reply failed result interrupts closed)
      (setf (codex-acp--state-prompt state)
            (cons (lambda (response) (setq result response)) #'ert-fail))
      (cl-letf (((symbol-function 'codex-acp--cancel-tools) #'ignore)
                ((symbol-function 'codex-acp--close)
                 (lambda (&rest _) (setq closed t)))
                ((symbol-function 'codex-acp--rpc)
                 (lambda (_state method params success failure &rest _)
                   (pcase method
                     ("turn/start" (setq reply success))
                     ("turn/interrupt" (push params interrupts) (setq failed failure))))))
        (unwind-protect
            (progn
              (codex-acp--send-turn state nil)
              (codex-acp--interrupt state)
              (if notification-first
                  (progn
                    (codex-acp--turn-notification state "turn/started" started)
                    (funcall reply `((turn . ,turn))))
                (funcall reply `((turn . ,turn)))
                (should-not interrupts)
                (codex-acp--turn-notification state "turn/started" started))
              (codex-acp--interrupt state)
              (should (equal interrupts '(((threadId . "thread") (turnId . "turn")))))
              (codex-acp--turn-notification
               state "turn/completed"
               `((threadId . "thread") (turn . ,(cons '(status . "interrupted") turn))))
              (should (equal (map-elt result 'stopReason) "cancelled"))
              (funcall failed '((message . "Late interrupt error")))
              (should-not closed))
          (when (timerp (codex-acp--state-cancel-timer state))
            (cancel-timer (codex-acp--state-cancel-timer state))))))))

(ert-deftest codex-acp-test-loads-text-history-larger-than-four-mib ()
  "A saved conversation's aggregate tool output can exceed four MiB."
  (let* ((items (vconcat
                 (cl-loop for index below 60
                          collect `((type . "commandExecution")
                                    (id . ,(number-to-string index))
                                    (aggregatedOutput . ,(make-string 5100 ?x))))))
         (turns (make-vector 16 `((items . ,items))))
         (wire (concat (json-serialize `((id . 1) (result . ((thread . ((turns . ,turns)))))))
                       "\n{\"id\":2,\"result\":null}\n"))
         (state (codex-acp--state-create :drain 'pending)))
    (should (> (string-bytes wire) (* 4 1024 1024)))
    (unwind-protect
        (progn
          (cl-loop for start from 0 below (length wire) by 65536
                   do (codex-acp--filter state (substring wire start (min (length wire) (+ start 65536))))
                   do (should-not (codex-acp--state-closed state)))
          (let ((restored (map-nested-elt (car (codex-acp--state-messages state)) '(result thread turns))))
            (should (= 16 (length restored)))
            (should (= 60 (length (map-elt (car restored) 'items))))
            (should (= 5100 (length (map-elt (car (map-elt (car restored) 'items)) 'aggregatedOutput)))))
          (should (= 2 (map-elt (cadr (codex-acp--state-messages state)) 'id))))
      (codex-acp--close state "Test complete"))))

(ert-deftest codex-acp-test-fragmented-history-restores-multiple-large-images ()
  "A history reply may contain several attachments beyond the JSON-only limit."
  (let* ((codex-acp-json-size-limit (* 4 1024 1024))
         (acp-image-max-bytes (* 4 1024 1024))
         (png (base64-decode-string
               "iVBORw0KGgoAAAANSUhEUgAAABAAAAAQCAIAAACQkWg2AAAAF0lEQVR4nGP4z8BAEiJN9aiGUQ1DSgMAkPn/Afnh+ngAAAAASUVORK5CYII="))
         (image (acp-image-from-data
                 "image/png" (concat png (make-string (- acp-image-max-bytes (length png)) 0))))
         (url (acp-image-to-data-url image))
         (thread `((turns . [((items . [((type . "userMessage") (id . "first")
                                         (content . [((type . "image") (url . ,url))]))
                                        ((type . "userMessage") (id . "second")
                                         (content . [((type . "image") (url . ,url))]))]))])))
         (wire (concat (json-serialize `((result . ((thread . ,thread)))))
                       "\n{\"id\":2,\"result\":null}\n"))
         (state (codex-acp--state-create :drain 'pending))
         updates input)
    (unwind-protect
        (progn
          (cl-loop for start from 0 below (length wire) by 65536
                   do (codex-acp--filter state (substring wire start (min (length wire) (+ start 65536))))
                   do (should-not (codex-acp--state-closed state)))
          (setq input (codex-acp--state-input state))
          (should (= 2 (length (codex-acp--state-messages state))))
          (should (= 2 (map-elt (cadr (codex-acp--state-messages state)) 'id)))
          (cl-letf (((symbol-function 'codex-acp--update)
                     (lambda (_state update) (push update updates))))
            (codex-acp--replay-thread
             state (map-nested-elt (car (codex-acp--state-messages state)) '(result thread))))
          (should (= 2 (length updates)))
          (dolist (update updates)
            (should (equal (map-elt update 'content) image))))
      (codex-acp--close state "Test complete"))
    (should-not (buffer-live-p input))))

(ert-deftest codex-acp-test-image-prefix-can-span-small-fragments ()
  (let* ((codex-acp-json-size-limit 64)
         (acp-image-max-bytes 96)
         (wire (concat "{\"url\":\"data:image/png;base64," (make-string 128 ?A) "\"}\n"))
         (state (codex-acp--state-create :drain 'pending)))
    (unwind-protect
        (progn
          (cl-loop for start from 0 below (length wire) by 7
                   do (codex-acp--filter state (substring wire start (min (length wire) (+ start 7))))
                   do (should-not (codex-acp--state-closed state)))
          (should (= 1 (length (codex-acp--state-messages state)))))
      (codex-acp--close state "Test complete"))))

(ert-deftest codex-acp-test-framing-still-rejects-excess-json-and-images ()
  (let ((codex-acp-json-size-limit 64)
        (acp-image-max-bytes 96))
    (dolist (wire (list (concat "{\"text\":\"" (make-string 65 ?x) "\"}\n")
                       (concat "{\"url\":\"data:image/png;base64," (make-string 129 ?A) "\"}\n")
                       (concat "{\"url\":\"data:image/png;base64," (make-string 128 ?A)
                               "\",\"text\":\"" (make-string 65 ?x) "\"}\n")
                       "{}{}\n"))
      (let ((state (codex-acp--state-create :drain 'pending)))
        (unwind-protect
            (progn
              (codex-acp--filter state wire)
              (should (codex-acp--state-closed state))
              (should-not (codex-acp--state-input state)))
          (codex-acp--close state "Test complete"))))))

(ert-deftest codex-acp-test-image-limit-is-independent-of-json-budget ()
  "Reject oversized images even when the whole reply fits the JSON budget."
  (let ((codex-acp-json-size-limit 1024)
        (acp-image-max-bytes 96))
    (dolist (fragment-size '(7 1024))
      (dolist (size '(128 129))
        (let* ((wire (concat "{\"url\":\"data:image/png;base64," (make-string size ?A) "\"}\n"))
               (state (codex-acp--state-create :drain 'pending)))
          (unwind-protect
              (progn
                (cl-loop for start from 0 below (length wire) by fragment-size
                         do (codex-acp--filter state (substring wire start (min (length wire) (+ start fragment-size)))))
                (if (= size 128)
                    (progn (should-not (codex-acp--state-closed state))
                           (should (= 1 (length (codex-acp--state-messages state)))))
                  (should (codex-acp--state-closed state))))
            (codex-acp--close state "Test complete")))))))

(ert-deftest codex-acp-test-tool-output-keeps-unicode-and-escapes-invalid-bytes ()
  "Undecodable command output must still reach the model and frontend."
  (let* ((process (make-pipe-process :name "codex-acp-byte-test" :noquery t))
         (state (codex-acp--state-create :process process :thread "fixture"))
         (text (concat "café 😀 " (decode-coding-string (unibyte-string 255) 'utf-8)
                       "\nExit status: 0"))
         (expected "café 😀 \\xFF\nExit status: 0") wire update)
    (setf (codex-acp--state-client state)
          (list (cons :notification-handlers (list (lambda (event) (setq update event))))))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (_process message) (setq wire message))))
            (codex-acp--tool-result state 1 text t))
          (let* ((reply (json-parse-string wire :object-type 'alist))
                 (content (map-nested-elt reply '(result contentItems))))
            (should (eq (map-nested-elt reply '(result success)) t))
            (should (equal (map-elt (aref content 0) 'text) expected)))
          (codex-acp--tool-update state '((callId . "fixture")) "completed" text)
          (let* ((content (map-nested-elt update '(params update content)))
                 (display (map-nested-elt (aref content 0) '(content text))))
            (should (equal display expected))
            (should (stringp (json-serialize update)))))
      (delete-process process))))

(ert-deftest codex-acp-test-json-null-roundtrip ()
  "Nullable response fields must agree with the outbound JSON representation."
  (let ((state (codex-acp--state-create :drain 'pending)))
    (codex-acp--filter state "{\"result\":{\"nextCursor\":nu")
    (should-not (codex-acp--state-messages state))
    (codex-acp--filter state "ll,\"name\":null,\"enabled\":false}}\n")
    (let ((result (map-elt (car (codex-acp--state-messages state)) 'result)))
      (should-not (map-elt result 'nextCursor))
      (should-not (map-elt result 'name))
      (should (eq (map-elt result 'enabled) :false))
      (should (stringp (json-serialize result :false-object :false :null-object nil))))))

(ert-deftest codex-acp-test-session-list-through-json-transport ()
  "A final real JSON page must yield usable titles and no further cursor."
  (with-temp-buffer
    (let* ((default-directory "/tmp/codex-acp-test-project/")
           (process (make-pipe-process :name "codex-acp-test" :noquery t))
           (state (codex-acp--state-create
                   :process process :initialized t :directory default-directory
                   :local-directory "/tmp/codex-acp-test-control/" :drain 'pending))
           (client (list (cons :codex-acp-state state)
                         (cons :codex-acp-native-directory default-directory)))
           wire result failure)
      (setf (codex-acp--state-client state) client)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'process-send-string)
                       (lambda (_process text) (setq wire text))))
              (codex-acp--request
               :client client :buffer (current-buffer)
               :request (acp-make-session-list-request :cwd default-directory)
               :on-success (lambda (value) (setq result value))
               :on-failure (lambda (value) (setq failure value))))
            (should (equal (map-elt (json-parse-string wire :object-type 'alist) 'method)
                           "thread/list"))
            (let ((params (map-elt (json-parse-string wire :object-type 'alist) 'params)))
              (should (equal (map-elt params 'cwd)
                             ["/tmp/codex-acp-test-project/" "/tmp/codex-acp-test-control/"]))
              (should (equal (map-elt params 'sourceKinds) ["cli" "vscode" "exec" "appServer" "unknown"])))
            (codex-acp--filter
             state
             (concat "{\"id\":1,\"result\":{\"data\":[{\"id\":\"saved\","
                     "\"name\":null,\"preview\":\"Saved title\",\"updatedAt\":null,"
                     "\"cwd\":\"/tmp/codex-acp-test-project\"},{\"id\":\"bridge\","
                     "\"name\":\"Bridge title\",\"cwd\":\"/tmp/codex-acp-test-control\"}],"
                     "\"nextCursor\":null}}\n"))
            (codex-acp--drain state)
            (should-not failure)
            (should-not (codex-acp--state-closed state))
            (should-not (codex-acp--state-pending state))
            (should-not (map-elt result 'nextCursor))
            (should (equal (map-elt (aref (map-elt result 'sessions) 0) 'title)
                           "Saved title"))
            (should-not (map-elt (aref (map-elt result 'sessions) 0) '_meta))
            (should-not (map-elt (aref (map-elt result 'sessions) 1) '_meta)))
        (codex-acp--close state "Test finished")))))

(ert-deftest codex-acp-test-history-keeps-remote-workspaces-separate ()
  "Remote paths must never discover native sessions from the local host."
  (let ((state (codex-acp--state-create :directory "/ssh:host:/work/project/"
                                       :local-directory "/tmp/remote-control/")))
    (should (equal (codex-acp--session-directories state) ["/tmp/remote-control/"]))
    (should-not (codex-acp--native-session-p state '((cwd . "/work/project"))))))


(ert-deftest codex-acp-test-resume-preserves-workspace-execution-mode ()
  (dolist (case '(("/work/project/" "/work/project" "native" native)
                  ("/work/project/" "/tmp/control" "native" emacs)
                  ("/work/project/" "/work/other" "native" nil)
                  ("/work/project/" "/work/project" "mismatch" nil)
                  ("/ssh:host:/work/project/" "/work/project" "native" nil)))
    (pcase-let ((`(,directory ,saved-cwd ,saved-id ,expected) case))
      (let* ((state (codex-acp--state-create :initialized t :directory directory
                                             :local-directory "/tmp/control/"))
             (history '((id . "native") (turns . [((id . "previous-turn"))])))
             replayed result failure)
        (unless (file-remote-p directory)
          (setf (codex-acp--state-client state)
                (list (cons :codex-acp-native-directory directory))))
        (cl-letf (((symbol-function 'codex-acp--rpc)
                   (lambda (_state method params success _failure &rest _)
                     (should (equal (map-elt params 'threadId) "native"))
                     (pcase method
                       ("thread/read"
                        (funcall success `((thread . ((id . ,saved-id) (cwd . ,saved-cwd))))))
                       ("thread/resume"
                        (should expected)
                        (if (eq expected 'native)
                            (progn
                              (should (equal (map-elt params 'cwd) "/work/project/"))
                              (should-not (map-contains-key params 'config))
                              (should-not (map-contains-key params 'sandbox)))
                          (should (equal (map-elt params 'cwd) "/tmp/control/"))
                          (should (equal (map-elt params 'sandbox) "read-only"))
                          (should (eq (gethash "features.shell_tool" (map-elt params 'config)) :false)))
                        (funcall success `((thread . ,history) (model . "fixture"))))
                       (_ (ert-fail method)))))
                  ((symbol-function 'codex-acp--replay-thread)
                   (lambda (_state thread) (setq replayed thread)))
                  ((symbol-function 'codex-acp--session-ready)
                   (lambda (_state id _model success &rest _)
                     (funcall success id))))
          (codex-acp--restore-session
           state `((sessionId . "native") (cwd . ,directory)) nil
           (lambda (id) (setq result id))
           (lambda (err) (setq failure err)))
          (if expected
              (progn
                (should (equal result "native"))
                (should (equal (codex-acp--state-thread state) result))
                (should (equal replayed history))
                (should (eq (codex-acp--native-p state) (eq expected 'native)))
                (should-not failure))
            (should (equal (map-elt failure 'message)
                           "Session does not belong to this Emacs project"))
            (should-not (codex-acp--state-thread state))
            (should-not replayed)))))))

(ert-deftest codex-acp-test-native-approval-round-trip-and-expiry ()
  (dolist (method '("item/commandExecution/requestApproval" "item/fileChange/requestApproval"))
    (let* ((state (codex-acp--state-create :thread "thread" :turn "turn" :prompt t))
           (client (list (cons :codex-acp-state state) '(:codex-acp-execution . native)
                         '(:request-handlers . t)))
           (params '((threadId . "thread") (turnId . "turn") (itemId . "item")
                     (availableDecisions . ("accept" "cancel"
                                            ((acceptWithExecpolicyAmendment . t))))))
           request updates wire)
      (setf (codex-acp--state-client state) client)
      (cl-letf (((symbol-function 'codex-acp--emit)
                 (lambda (_state hook message)
                   (should (eq hook :request-handlers))
                   (setq request message)))
                ((symbol-function 'codex-acp--write)
                 (lambda (_state message) (push message wire)))
                ((symbol-function 'codex-acp--update)
                 (lambda (_state update) (push update updates))))
        (codex-acp--dispatch state `((id . 0) (method . ,method) (params . ,params)))
        (should (equal (mapcar (lambda (option) (map-elt option 'optionId))
                              (map-nested-elt request '(params options)))
                       '("accept" "cancel")))
        (should (equal (map-nested-elt request '(params toolCall kind))
                       (if (string-match-p "command" method) "execute" "edit")))
        (let ((response (acp-make-session-request-permission-response
                         :request-id 0 :option-id "accept")))
          (codex-acp--response :client client :response response)
          (codex-acp--response :client client :response response)
          (should (equal wire '(((id . 0) (result . ((decision . "accept"))))))))
        (codex-acp--dispatch state `((id . 1) (method . ,method) (params . ,params)))
        (codex-acp--notification state "serverRequest/resolved"
                                 '((threadId . "thread") (requestId . 1)))
        (should (equal (map-elt (car updates) 'requestId) 1))
        (codex-acp--response :client client
                             :response (acp-make-session-request-permission-response
                                        :request-id 1 :option-id "accept"))
        (should (= 1 (length wire)))
        (should-not (codex-acp--state-permissions state))
        (codex-acp--dispatch state `((id . 2) (method . ,method) (params . ,params)))
        (setf (codex-acp--state-cancelling state) t)
        (codex-acp--response :client client
                             :response (acp-make-session-request-permission-response
                                        :request-id 2 :option-id "accept"))
        (should (equal (map-nested-elt (car wire) '(result decision)) "cancel"))))))

(ert-deftest codex-acp-test-fork-through-json-transport ()
  "Fork config must cross the actual encoder, including dotted string keys."
  (with-temp-buffer
    (let* ((process (make-pipe-process :name "codex-acp-fork-wire-test" :noquery t))
           (state (codex-acp--state-create
                   :process process :initialized t :directory "/tmp/fork-project/"
                   :local-directory "/tmp/fork-control/" :drain 'pending))
           (client (list (cons :codex-acp-state state))) wire result failure)
      (setf (codex-acp--state-client state) client)
      (unwind-protect
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (_process text) (push text wire)))
                    ((symbol-function 'codex-acp--session-ready)
                     (lambda (_state id _model success &rest _)
                       (funcall success `((sessionId . ,id))))))
            (codex-acp--request
             :client client :buffer (current-buffer)
             :request (acp-make-session-fork-request :session-id "parent" :cwd "/tmp/fork-project/")
             :on-success (lambda (value) (setq result value))
             :on-failure (lambda (value) (setq failure value)))
            (should (equal (map-elt (json-parse-string (car wire) :object-type 'alist) 'method) "thread/read"))
            (codex-acp--filter state "{\"id\":1,\"result\":{\"thread\":{\"id\":\"parent\",\"cwd\":\"/tmp/fork-control/\"}}}\n")
            (codex-acp--drain state)
            (should-not failure)
            (let* ((request (json-parse-string (car wire) :false-object :false))
                   (params (gethash "params" request))
                   (config (gethash "config" params)))
              (should (equal (gethash "method" request) "thread/fork"))
              (should (equal (gethash "threadId" params) "parent"))
              (should (equal (gethash "cwd" params) "/tmp/fork-control/"))
              (dolist (pair codex-acp--config)
                (unless (hash-table-p (cdr pair))
                  (should (equal (gethash (car pair) config 'absent) (cdr pair)))))
              (should (hash-table-p (gethash "mcp_servers" config)))
              (should (zerop (hash-table-count (gethash "mcp_servers" config)))))
            (codex-acp--filter state "{\"id\":2,\"result\":{\"thread\":{\"id\":\"child\"},\"model\":\"fixture\"}}\n")
            (codex-acp--drain state)
            (should-not failure)
            (should (equal (map-elt result 'sessionId) "child"))
            (should-not (codex-acp--state-pending state)))
        (codex-acp--close state "Test finished")))))

(defmacro codex-acp-test-with-title (&rest body)
  "Run BODY with isolated naming state and recorded protocol requests."
  (declare (indent 0) (debug t))
  `(let* ((state (codex-acp--state-create :thread "main" :model "test-model"
                                         :directory "/tmp/title-project/"
                                         :local-directory "/tmp/title-control/"))
          (requests (make-hash-table :test 'equal))
          methods updates diagnostics)
     (setf (codex-acp--state-client state)
           (list (cons :notification-handlers (list (lambda (value) (push value updates))))
                 (cons :error-handlers (list (lambda (value) (push value diagnostics))))))
     (let ((title (codex-acp--title-state state)))
       (cl-letf (((symbol-function 'codex-acp--rpc)
                  (lambda (_state method params success failure &optional isolated)
                    ;; Exercise the native JSON boundary even with fake I/O.
                    (should (stringp (json-serialize params :null-object nil :false-object :false)))
                    (push method methods)
                    (puthash method (list params success failure isolated) requests))))
         (unwind-protect (progn ,@body)
           (setf (codex-acp--state-closed state) t)
           (codex-acp--title-stop state))))))

(defun codex-acp-test-title-reply (requests method result)
  "Reply to recorded METHOD in REQUESTS with RESULT."
  (let ((request (gethash method requests)))
    (should request)
    (remhash method requests)
    (funcall (nth 1 request) result)))

(defun codex-acp-test-title-generate (state requests)
  "Start STATE's auxiliary turn by replying to its recorded REQUESTS."
  (codex-acp-test-title-reply requests "thread/start" '((thread . ((id . "naming")))))
  (codex-acp-test-title-reply requests "turn/start" '((turn . ((id . "naming-turn")))))
  (codex-acp--notification
   state "item/completed"
   '((threadId . "naming") (turnId . "naming-turn")
     (item . ((type . "agentMessage") (text . "{\"title\":\"Brief task title\"}")))))
  (codex-acp--notification
   state "turn/completed"
   '((threadId . "naming") (turn . ((id . "naming-turn") (status . "completed"))))))

(ert-deftest codex-acp-test-title-follows-success-without-owning-main-turn ()
  "Naming is tool-free, persists once, and never completes a subsequent prompt."
  (codex-acp-test-with-title
    (let (completed)
      (codex-acp--prepare-prompt
       state '(((type . "text") (text . "@context.org:1-4\n\nExplain task: café, quotes\" and emoji 😀")))
       (lambda (_) (setq completed t)) (lambda (_) (ert-fail "Main turn failed")))
      (should-not (gethash "thread/start" requests))
      (codex-acp-test-title-reply requests "thread/inject_items" nil)
      (codex-acp-test-title-reply requests "turn/start" '((turn . ((id . "main-turn")))))
      (codex-acp--notification state "item/agentMessage/delta"
                               '((threadId . "main") (turnId . "main-turn") (delta . "Answer")))
      (codex-acp--notification state "turn/completed"
                               '((threadId . "main") (turn . ((id . "main-turn") (status . "completed")))))
      (should completed)
      (let* ((request (gethash "thread/start" requests)) (params (car request)))
        (should (nth 3 request))
        (should (eq (map-elt params 'ephemeral) t))
        (should (equal (map-elt params 'environments) []))
        (should (equal (map-elt params 'dynamicTools) []))
        (should (equal (map-elt params 'approvalPolicy) "never")))
      (should (equal (codex-acp--title-response title) "Answer"))
      (setf (codex-acp--state-prompt state) 'next-prompt)
      (codex-acp-test-title-generate state requests)
      (should (eq (codex-acp--state-prompt state) 'next-prompt))
      (should (= (length updates) 1))
      (codex-acp-test-title-reply requests "thread/read" '((thread . ((name . nil)))))
      (should (equal (map-elt (car (gethash "thread/name/set" requests)) 'threadId) "main"))
      (codex-acp-test-title-reply requests "thread/name/set" nil)
      (should (equal (codex-acp--title-name title) "Brief task title"))
      (should (equal (map-nested-elt (car updates) '(params update sessionUpdate)) "session_info_update"))
      (should-not (codex-acp--title-timer title))
      (should-not diagnostics)
      (codex-acp--title-start state)
      (should (= (cl-count "thread/start" methods :test #'equal) 1)))))

(ert-deftest codex-acp-test-title-preserves-existing-and-concurrent-names ()
  "Known names and names discovered immediately before saving take precedence."
  (codex-acp-test-with-title
    (codex-acp--title-ready state '((name . "Existing name") (preview . "long preview")))
    (should-not methods)
    (should (equal (codex-acp--title-name title) "Existing name")))
  (codex-acp-test-with-title
    (codex-acp--title-ready state '((name . nil) (preview . "old unnamed task")))
    (should (equal (codex-acp--title-input title) "old unnamed task"))
    (codex-acp-test-title-generate state requests)
    (codex-acp-test-title-reply requests "thread/read" '((thread . ((name . "Manual rename")))))
    (should-not (gethash "thread/name/set" requests))
    (should (equal (codex-acp--title-name title) "Manual rename")))
  (codex-acp-test-with-title
    (codex-acp--title-ready state '((preview . "unnamed task")))
    (codex-acp-test-title-reply requests "thread/start" '((thread . ((id . "naming")))))
    (codex-acp-test-title-reply requests "turn/start" '((turn . ((id . "naming-turn")))))
    (codex-acp--notification state "thread/name/updated"
                             '((threadId . "main") (threadName . "Renamed while generating")))
    (should (gethash "turn/interrupt" requests))
    (should (eq (codex-acp--title-phase title) 'done))
    (codex-acp--notification state "turn/completed"
                             '((threadId . "naming") (turn . ((id . "naming-turn") (status . "completed")))))
    (should-not (gethash "thread/name/set" requests))
    (should (equal (codex-acp--title-name title) "Renamed while generating"))))

(ert-deftest codex-acp-test-title-invalid-output-is-isolated ()
  "Malformed, empty, multiline and excessively large outputs cannot fail a chat."
  (dolist (output '("not JSON" "true" "{\"title\":\" \"}" "{\"title\":\"one\\ntwo\"}"))
    (codex-acp-test-with-title
      (codex-acp--title-ready state '((preview . "unnamed task")))
      (codex-acp-test-title-reply requests "thread/start" '((thread . ((id . "naming")))))
      (codex-acp-test-title-reply requests "turn/start" '((turn . ((id . "naming-turn")))))
      (setf (codex-acp--state-prompt state) 'active
            (codex-acp--title-output title) output)
      (codex-acp--notification state "turn/completed"
                               '((threadId . "naming") (turn . ((id . "naming-turn") (status . "completed")))))
      (should diagnostics)
      (should-not (codex-acp--state-closed state))
      (should (eq (codex-acp--state-prompt state) 'active))
      (should-not (gethash "thread/name/set" requests))))
  (codex-acp-test-with-title
    (codex-acp--title-ready state '((preview . "unnamed task")))
    (codex-acp-test-title-reply requests "thread/start" '((thread . ((id . "naming")))))
    (codex-acp--notification state "item/agentMessage/delta"
                             `((threadId . "naming") (delta . ,(make-string 2049 ?x))))
    (should diagnostics)
    (should (eq (codex-acp--title-phase title) 'done))))

(ert-deftest codex-acp-test-title-timeout-and-close-release-resources ()
  "Timeout cleans up only naming; disconnect cancels its timers quietly."
  (codex-acp-test-with-title
    (codex-acp--title-ready state '((preview . "unnamed task")))
    (codex-acp-test-title-reply requests "thread/start" '((thread . ((id . "naming")))))
    (codex-acp-test-title-reply requests "turn/start" '((turn . ((id . "naming-turn")))))
    (codex-acp--title-stop state '((message . "Title generation timed out")))
    (should-not (codex-acp--state-closed state))
    (should-not (codex-acp--title-timer title))
    (should-not (codex-acp--title-thread title))
    (codex-acp-test-title-reply requests "turn/interrupt" nil)
    (should (gethash "thread/unsubscribe" requests))
    (should (= (length diagnostics) 1)))
  (codex-acp-test-with-title
    (codex-acp--title-ready state '((preview . "unnamed task")))
    (codex-acp--close state "Test disconnect")
    (should-not (codex-acp--title-timer title))
    (should (eq (codex-acp--title-phase title) 'done))
    (should-not diagnostics)))

(ert-deftest codex-acp-test-title-control-timeout-does-not-close-transport ()
  "An auxiliary start timeout must not close the shared main transport."
  (let* ((process (make-pipe-process :name "codex-title-timeout-test" :noquery t))
         (state (codex-acp--state-create :process process))
         (codex-acp-request-timeout 0.01)
         failed)
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string) #'ignore))
          (codex-acp--rpc state "thread/start" nil #'ignore (lambda (_) (setq failed t)) t)
          (let ((deadline (+ (float-time) 1)))
            (while (and (not failed) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (should failed)
          (should-not (codex-acp--state-closed state))
          (should (process-live-p process)))
      (codex-acp--close state "Test finished"))))

(ert-deftest codex-acp-test-title-generation-deadline-preserves-main-prompt ()
  "The actual naming deadline must report once and leave a running chat intact."
  (codex-acp-test-with-title
    (let ((codex-acp-title-timeout 0.01))
      (setf (codex-acp--state-prompt state) 'main-prompt)
      (codex-acp--title-ready state '((preview . "task")))
      (let ((deadline (+ (float-time) 1)))
        (while (and (not diagnostics) (< (float-time) deadline))
          (accept-process-output nil 0.02)))
      (should (= (length diagnostics) 1))
      (should (eq (codex-acp--title-phase title) 'done))
      (should-not (codex-acp--title-timer title))
      (should-not (codex-acp--state-closed state))
      (should (eq (codex-acp--state-prompt state) 'main-prompt)))))

(ert-deftest codex-acp-test-title-late-starts-are-released ()
  "Late thread and turn acknowledgements cannot resurrect cancelled naming."
  (codex-acp-test-with-title
    (codex-acp--title-ready state '((preview . "task")))
    (codex-acp--title-stop state '((message . "Timed out")))
    (codex-acp-test-title-reply requests "thread/start" '((thread . ((id . "late-thread")))))
    (should (equal (map-elt (car (gethash "thread/unsubscribe" requests)) 'threadId) "late-thread"))
    (should-not (gethash "turn/start" requests))
    (should (eq (codex-acp--title-phase title) 'done)))
  (codex-acp-test-with-title
    (codex-acp--title-ready state '((preview . "task")))
    (codex-acp-test-title-reply requests "thread/start" '((thread . ((id . "naming")))))
    (codex-acp--title-stop state '((message . "Timed out")))
    (codex-acp-test-title-reply requests "turn/start" '((turn . ((id . "late-turn")))))
    (should (equal (map-elt (car (gethash "turn/interrupt" requests)) 'turnId) "late-turn"))
    (should (eq (codex-acp--title-phase title) 'done))))

(ert-deftest codex-acp-test-title-skips-failed-turns-and-bounds-source ()
  "Failure or cancellation cannot trigger naming; large context keeps its tail."
  (let ((excerpt (codex-acp--title-excerpt (concat "begin" (make-string 10000 ?x) "actual task") 8000)))
    (should (<= (length excerpt) 8000))
    (should (string-prefix-p "begin" excerpt))
    (should (string-suffix-p "actual task" excerpt)))
  (dolist (cancelled '(nil t))
    (codex-acp-test-with-title
      (setf (codex-acp--title-input title) "task"
            (codex-acp--state-prompt state) (cons #'ignore #'ignore))
      (codex-acp--finish state (unless cancelled '((message . "Failed"))) cancelled)
      (should-not methods)
      (should-not (codex-acp--title-attempted title)))))

(ert-deftest codex-acp-test-failure-callbacks-support-one-two-and-rest-arguments ()
  "Report failures in the conversation buffer using acp.el's callback shapes."
  (with-temp-buffer
    (let* ((context (current-buffer))
           (state (codex-acp--state-create))
           (client (list (cons :context-buffer context)
                         (cons :codex-acp-state state)))
           error-data raw callback-buffer rest)
      (dolist (callback
               (list (lambda (err)
                       (setq error-data err callback-buffer (current-buffer)))
                     (lambda (err message)
                       (setq error-data err raw message
                             callback-buffer (current-buffer)))
                     (lambda (&rest arguments)
                       (setq rest arguments raw (cadr arguments)))))
        (setq error-data nil raw 'unset callback-buffer nil rest nil)
        (with-temp-buffer
          (codex-acp--request
           :client client :request '((:method . "unsupported"))
           :on-failure callback))
        (if rest
            (progn
              (should (= (length rest) 2))
              (should-not (cadr rest)))
          (should (string-match-p "Unsupported ACP method"
                                  (map-elt error-data 'message)))
          (should (eq callback-buffer context))))
      (should-not raw))))

(ert-deftest codex-acp-test-asynchronous-failure-supports-two-argument-callback ()
  "A deferred transport failure must settle a frontend's pending request."
  (let* ((state (codex-acp--state-create :initialized t :directory "/tmp/test/"))
         (client (list (cons :codex-acp-state state)))
         fail result)
    (cl-letf (((symbol-function 'codex-acp--rpc)
               (lambda (_state _method _params _success failure &rest _)
                 (setq fail failure))))
      (codex-acp--request
       :client client
       :request (acp-make-session-new-request :cwd "/tmp/test/")
       :on-failure (lambda (err raw) (setq result (list err raw))))
      (should-not result)
      (funcall fail '((message . "Deferred failure")))
      (should (equal result '(((message . "Deferred failure")) nil))))))

(defconst codex-acp-test-effort-models
  [((model . "deep") (displayName . "Deep") (defaultReasoningEffort . "medium")
    (supportedReasoningEfforts . [((reasoningEffort . "medium")) ((reasoningEffort . "ultra"))]))
   ((model . "fast") (displayName . "Fast") (defaultReasoningEffort . "low")
    (supportedReasoningEfforts . [((reasoningEffort . "low")) ((reasoningEffort . "medium"))]))
   ((model . "plain") (displayName . "Plain") (supportedReasoningEfforts . []))])

(ert-deftest codex-acp-test-effort-settings-and-subsequent-turns ()
  "Only advertised values may change settings, and every turn carries effort."
  (let* ((state (codex-acp--state-create :thread "main" :model "deep"
                                       :directory "/tmp/effort-project/"
                                       :models codex-acp-test-effort-models))
         (client (list (cons :codex-acp-state state)))
         result failure wire)
    (setf (codex-acp--state-client state) client)
    (cl-labels ((select (id value &optional session-id)
                  (setq result nil failure nil)
                  (codex-acp--request
                   :client client
                   :request (acp-make-session-set-config-option-request
                             :session-id (or session-id "main") :config-id id :value value)
                   :on-success (lambda (value) (setq result value))
                   :on-failure (lambda (value) (setq failure value)))))
      (select "model" "deep")
      (should-not failure)
      (should (equal (map-elt (aref (map-elt result 'configOptions) 1) 'currentValue) "medium"))
      (select "effort" "ultra")
      (should-not failure)
      (should (equal (map-elt (codex-acp--state-client state) :codex-acp-effort) "ultra"))
      (select "effort" "low")
      (should failure)
      (select "effort" "medium" "other-session")
      (should failure)
      (setf (codex-acp--state-prompt state) t)
      (select "effort" "medium")
      (should failure)
      (cl-letf (((symbol-function 'codex-acp--rpc)
                 (lambda (_state method params success &rest _)
                   (if (equal method "thread/inject_items") (funcall success nil)
                     (should (equal method "turn/start"))
                     (push (json-parse-string (json-serialize params :null-object nil)
                                             :object-type 'alist) wire)))))
        (dotimes (_ 2) (codex-acp--start-turn state '(((type . "text") (text . "test"))))))
      (should (= (length wire) 2))
      (dolist (params wire)
        (should (equal (map-elt params 'model) "deep"))
        (should (equal (map-elt params 'effort) "ultra")))
      (setf (codex-acp--state-prompt state) nil)
      (select "model" "fast")
      (should-not failure)
      (should (equal (map-elt (codex-acp--state-client state) :codex-acp-effort) "low"))
      (should (equal (mapcar (lambda (item) (map-elt item 'value))
                            (append (map-elt (aref (map-elt result 'configOptions) 1) 'options) nil))
                     '("low" "medium")))
      (select "effort" "medium")
      (select "model" "deep")
      (should (equal (map-elt (codex-acp--state-client state) :codex-acp-effort) "medium"))
      (select "model" "plain")
      (should (= (length (map-elt result 'configOptions)) 1))
      (should-not (map-elt (codex-acp--state-client state) :codex-acp-effort))
      (select "effort" "medium")
      (should failure))))

(ert-deftest codex-acp-test-effort-session-ready-and-legacy-change ()
  "Advertise the restored effort, and refresh options for legacy model changes."
  (let* ((state (codex-acp--state-create))
         (client (list (cons :codex-acp-state state)))
         result update failure)
    (setf (codex-acp--state-client state) client)
    (cl-letf (((symbol-function 'codex-acp--rpc)
               (lambda (_state method _params success &rest _)
                 (should (equal method "model/list"))
                 (funcall success `((data . ,codex-acp-test-effort-models)))))
              ((symbol-function 'codex-acp--title-ready) #'ignore)
              ((symbol-function 'codex-acp--refresh-skills) #'ignore)
              ((symbol-function 'codex-acp--update)
               (lambda (_state value) (setq update value))))
      (codex-acp--session-ready state "main" "deep" (lambda (value) (setq result value)) nil "ultra")
      (should (equal (map-elt (aref (map-elt result 'configOptions) 1) 'currentValue) "ultra"))
      (codex-acp--request
       :client client :request (acp-make-session-set-model-request :session-id "main" :model-id "fast")
       :on-failure (lambda (value) (setq failure value)))
      (should-not failure)
      (should (equal (map-elt update 'sessionUpdate) "config_option_update"))
      (should (equal (map-elt (aref (map-elt update 'configOptions) 1) 'currentValue) "low")))))

(ert-deftest codex-acp-test-model-catalog-pages-and-custom-selection ()
  "Publish every page and custom model, preserving catalog effort metadata."
  (let* ((codex-acp-extra-models '("gpt-6.2-sol" "gpt-6.2-astra" "gpt-6.2-sol"))
         (state (codex-acp--state-create :directory "/tmp/model-project/"))
         (client (list (cons :codex-acp-state state)))
         requests result failure wire)
    (setf (codex-acp--state-client state) client)
    (cl-letf (((symbol-function 'codex-acp--rpc)
               (lambda (_state method params success fail &rest _)
                 (should (equal method "model/list"))
                 (push (list params success fail) requests)))
              ((symbol-function 'codex-acp--title-ready) #'ignore)
              ((symbol-function 'codex-acp--refresh-skills) #'ignore))
      (codex-acp--session-ready
       state "main" "gpt-6.2-astra" (lambda (value) (setq result value)) nil "max")
      (should-not result)
      (should (eq (map-elt (caar requests) 'includeHidden) :false))
      (should-not (map-elt (caar requests) 'cursor))
      (funcall (nth 1 (car requests))
               '((data . [((model . "fast") (displayName . "Fast"))])
                 (nextCursor . "page-2")))
      (should-not result)
      (should-not (codex-acp--state-models state))
      (should (equal (map-elt (caar requests) 'cursor) "page-2"))
      (funcall (nth 1 (car requests))
               '((data . [((model . "gpt-6.2-astra") (displayName . "GPT-6.2 Astra")
                           (defaultReasoningEffort . "high")
                           (supportedReasoningEfforts . [((reasoningEffort . "high"))
                                                         ((reasoningEffort . "max"))]))])
                 (nextCursor . nil))))
    (should (equal (mapcar (lambda (item) (map-elt item 'modelId))
                          (append (map-nested-elt result '(models availableModels)) nil))
                   '("fast" "gpt-6.2-astra" "gpt-6.2-sol")))
    (should (equal (map-elt (aref (map-elt result 'configOptions) 1) 'currentValue) "max"))
    (should (equal (map-elt (aref (codex-acp--state-models state) 1) 'displayName)
                   "GPT-6.2 Astra"))
    (codex-acp--request
     :client client
     :request (acp-make-session-set-config-option-request
               :session-id "main" :config-id "model" :value "gpt-6.2-sol")
     :on-success (lambda (value) (setq result value))
     :on-failure (lambda (value) (setq failure value)))
    (should-not failure)
    (should (= (length (map-elt result 'configOptions)) 1))
    (should-not (map-elt (codex-acp--state-client state) :codex-acp-effort))
    (setf (codex-acp--state-prompt state) t)
    (cl-letf (((symbol-function 'codex-acp--rpc)
               (lambda (_state method params success &rest _)
                 (if (equal method "thread/inject_items") (funcall success nil)
                   (should (equal method "turn/start"))
                   (setq wire params)))))
      (codex-acp--start-turn state '(((type . "text") (text . "test")))))
    (should (equal (map-elt wire 'model) "gpt-6.2-sol"))
    (should-not (map-elt wire 'effort))))

(ert-deftest codex-acp-test-model-catalog-failure-keeps-custom-and-current ()
  "A later page failure discards partial metadata and keeps the current model."
  (let* ((codex-acp-extra-models '("gpt-6.2-sol"))
         (state (codex-acp--state-create :models codex-acp-test-effort-models))
         (client (list (cons :codex-acp-state state)))
         result diagnostic)
    (setf (codex-acp--state-client state) client)
    (cl-letf (((symbol-function 'codex-acp--rpc)
               (lambda (_state _method params success failure &rest _)
                 (if (map-elt params 'cursor)
                     (funcall failure '((message . "Catalog offline")))
                   (funcall success '((data . [((model . "partial"))])
                                      (nextCursor . "page-2"))))))
              ((symbol-function 'codex-acp--emit)
               (lambda (_state handlers value)
                 (when (eq handlers :error-handlers) (setq diagnostic value))))
              ((symbol-function 'codex-acp--title-ready) #'ignore)
              ((symbol-function 'codex-acp--refresh-skills) #'ignore))
      (codex-acp--session-ready
       state "main" "restored-model" (lambda (value) (setq result value)) nil "high"))
    (should (string-match-p "Catalog offline" (map-elt diagnostic 'message)))
    (should (equal (mapcar (lambda (item) (map-elt item 'model))
                          (append (codex-acp--state-models state) nil))
                   '("gpt-6.2-sol" "restored-model")))
    (should (equal (map-nested-elt result '(models currentModelId)) "restored-model"))
    (should (equal (map-elt (aref (map-elt result 'configOptions) 0) 'currentValue)
                   "restored-model"))
    (should (= (length (map-elt result 'configOptions)) 1))
    (should (equal (map-elt (codex-acp--state-client state) :codex-acp-effort) "high"))))

(ert-deftest codex-acp-test-model-catalog-repeated-cursor-fails ()
  "A repeated cursor must fail instead of requesting an endless catalog."
  (let ((state (codex-acp--state-create)) (calls 0) result failure)
    (cl-letf (((symbol-function 'codex-acp--rpc)
               (lambda (_state _method _params success &rest _)
                 (cl-incf calls)
                 (should (<= calls 2))
                 (funcall success '((data . []) (nextCursor . "repeated"))))))
      (codex-acp--list-models state (lambda (value) (setq result value))
                              (lambda (value) (setq failure value))))
    (should (= calls 2))
    (should-not result)
    (should (equal (map-elt failure 'message) "Codex returned an invalid model list cursor"))))

(provide 'codex-acp-test)
;;; codex-acp-test.el ends here
