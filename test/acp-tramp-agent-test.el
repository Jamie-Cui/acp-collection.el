;;; acp-tramp-agent-test.el --- Workspace delegation regressions -*- lexical-binding: t; no-byte-compile: t -*-

(require 'ert)
(require 'acp-tramp)
(require 'claude-acp)
(require 'dsh-acp)
(require 'pi-acp)
(require 'agy-acp)

(ert-deftest acp-tramp-agent-factories-use-the-shared-client-only-for-tramp ()
  (dolist (factory '(claude-acp-make-client dsh-acp-make-client pi-acp-make-client
                     agy-acp-make-client))
    (with-temp-buffer
      (let ((local (funcall factory)))
        (should-not (map-elt local :acp-tramp-session)))
      (setq default-directory "/ssh:example.invalid:/project/")
      (let* ((client (funcall factory))
             (state (map-elt client :acp-tramp-session))
             (init (acp-tramp--prepare-request
                    state (acp-make-initialize-request :protocol-version 1
                                                       :read-text-file-capability t)))
             (list-request
              (acp-tramp--prepare-request
               state `((:method . "session/list") (:params . ((cwd . ,default-directory)))))))
        (should (equal (acp-tramp--session-directory state) default-directory))
        (should-not (file-remote-p (acp-tramp--session-control state)))
        (should (eq (map-nested-elt init '(:params clientCapabilities fs readTextFile)) :false))
        (should (eq (map-nested-elt init '(:params clientCapabilities terminal)) :false))
        (should (equal (map-nested-elt list-request '(:params cwd))
                       (directory-file-name (acp-tramp--session-control state))))
        (should-not (map-elt client :process))))))

(ert-deftest acp-tramp-agy-selects-the-restricted-agent-and-its-workspace-mcp ()
  (let ((acp-tramp-control-directory (make-temp-file "agy-tramp-test-" t)))
    (unwind-protect
        (with-temp-buffer
          (setq default-directory "/ssh:example.invalid:/project/")
          (let* ((client (agy-acp-make-client))
                 (state (map-elt client :acp-tramp-session))
                 (control (acp-tramp--session-control state))
                 (socket-dir (expand-file-name "local-socket" control))
                 (default-directory control))
            (setf (acp-tramp--session-socket-directory state) socket-dir)
            (agy-acp--prepare-workspace client socket-dir)
            (should (equal (map-elt client :command-params)
                           '("acp" "--agent" "emacs-tramp-workspace"
                             "--include-default-customizations=false")))
            (with-temp-buffer
              (insert-file-contents
               (expand-file-name ".agents/agents/emacs-tramp-workspace.md" control))
              (should (search-forward "inheritMcp: false" nil t))
              (should (search-forward "tools: [send_message]" nil t)))
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (_) "/example/bin/node")))
              (dolist (method '("session/new" "session/load" "session/resume"))
                (let* ((request (acp-tramp--prepare-request
                                 state `((:method . ,method)
                                          (:params . ((cwd . "/ssh:example.invalid:/project/")
                                                      (mcpServers . [ignored])
                                                      (additionalDirectories . [ignored]))))))
                       (servers (map-nested-elt request '(:params mcpServers)))
                       (server (aref servers 0)))
                  (should (= (length servers) 1))
                  (should (equal (map-elt server 'name) "tramp_workspace"))
                  (should (equal (map-elt server 'command) "/example/bin/node"))
                  (should (equal (map-elt server 'args) (vector acp-tramp-tool-script)))
                  (should (equal (map-elt server 'env)
                                 `[((name . "ACP_TRAMP_SOCKET")
                                    (value . ,(expand-file-name "tool" socket-dir)))
                                   ((name . "ACP_TRAMP_WORKSPACE") (value . "/project/"))]))
                  (should (equal (map-nested-elt request '(:params additionalDirectories))
                                 [])))))))
      (delete-directory acp-tramp-control-directory t))))

(ert-deftest acp-tramp-agent-write-approval-is-bound-to-the-active-tool ()
  (let* ((peer (make-pipe-process :name "acp-tramp-approval-test" :noquery t))
         (client (acp-make-client :command "unused"))
         (state (acp-tramp--session-create :client client :active t :peers (list peer)
                                           :serial 0 :session-id "fixture"))
         (request '((tool . "tramp_write_file")
                    (arguments . ((path . "file.txt") (text . "fixture")))))
         pending executed rejected)
    (push (cons :acp-tramp-session state) client)
    (map-put! client :request-handlers (list (lambda (value) (setq pending value))))
    (cl-letf (((symbol-function 'acp-tramp--execute)
               (lambda (_state _peer tool args) (setq executed (cons tool args))))
              ((symbol-function 'acp-tramp--reply)
               (lambda (_state _peer _success text) (setq rejected text))))
      (unwind-protect
          (progn
            (acp-tramp--dispatch state peer request)
            (should pending)
            (should-not executed)
            (acp-tramp--response
             :client client
             :response '((:request-id . "acp-tramp/invalid")
                         (:result . ((outcome . ((outcome . "selected") (optionId . "allow")))))))
            (should-not executed)
            (acp-tramp--response
             :client client
             :response `((:request-id . ,(map-elt pending 'id))
                         (:result . ((outcome . ((outcome . "selected") (optionId . "allow")))))))
            (should (equal executed '("tramp_write_file" (path . "file.txt") (text . "fixture"))))
            (setf (acp-tramp--session-active state) 'cancelling)
            (acp-tramp--dispatch state peer request)
            (should (equal rejected "Workspace tools require an active turn")))
        (delete-process peer)))))

(ert-deftest acp-tramp-agent-prompt-error-releases-the-turn ()
  (let* ((client (acp-make-client :command "unused"))
         (state (acp-tramp--session-create :client client :session-id "fixture"))
         (error-data '((code . -32000) (message . "Authentication required")))
         (message '((:object (error . "fixture"))))
         failure)
    (push (cons :acp-tramp-session state) client)
    (cl-letf (((symbol-function 'acp--request-sender)
               (cl-function
                (lambda (&key on-failure &allow-other-keys)
                  (should (acp-tramp--session-active state))
                  (acp--call-request-failure
                   :client client :incoming-response `((:on-failure . ,on-failure))
                   :error-data error-data :message message)))))
      (acp-tramp--request
       :client client
       :request (acp-make-session-prompt-request :session-id "fixture"
                                                 :prompt [((type . "text") (text . "test"))])
       :on-failure (lambda (error raw) (setq failure (list error raw))))
      (should (equal failure (list error-data message)))
      (should-not (acp-tramp--session-active state)))))

(ert-deftest acp-tramp-agent-restores-only-history-from-its-workspace ()
  (let* ((client (acp-make-client :command "unused"))
         (state (acp-tramp--session-create :client client :control "/tmp/acp-fixture/control/"
                                           :directory "/ssh:fixture:/project/"))
         (entries [((sessionId . "local") (cwd . "/tmp/acp-fixture/local"))
                   ((sessionId . "remote") (cwd . "/tmp/acp-fixture/control"))])
         requests failure)
    (push (cons :acp-tramp-session state) client)
    (should (equal (map-elt (acp-tramp--translate-session-list state (list (cons 'sessions entries)))
                            'sessions)
                   [((cwd . "/ssh:fixture:/project/") (sessionId . "remote"))]))
    (cl-letf (((symbol-function 'acp--request-sender)
               (cl-function
                (lambda (&key request on-success &allow-other-keys)
                  (let ((method (map-elt request :method)))
                    (push method requests)
                    (when (equal method "session/list")
                      (funcall on-success (list (cons 'sessions entries)))))))))
      (acp-tramp--request
       :client client :request (acp-make-session-load-request :cwd "/ssh:fixture:/project/"
                                                             :session-id "local")
       :on-failure (lambda (error) (setq failure error)))
      (should (equal requests '("session/list")))
      (should (equal (map-elt failure 'message) "Session does not belong to this TRAMP workspace"))
      (should-not (acp-tramp--session-opening state)))))

(provide 'acp-tramp-agent-test)
;;; acp-tramp-agent-test.el ends here
