;;; acp-tramp.el --- Shared TRAMP workspace operations for ACP -*- lexical-binding: t -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Assisted-by: Codex:GPT-6
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; URL: https://github.com/Jamie-Cui/acp-collection.el
;; Keywords: tools, processes
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; Submit trusted workspace jobs with `acp-tramp-call'.  The local
;; tramp-async subprocess loads this library to execute file, command and
;; skill operations on the session host.

;;; Code:

(require 'cl-lib)
(require 'tramp-async)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'tramp)

(declare-function tramp-async-worker--read "tramp-async-worker" (path max-bytes))
(declare-function acp--start-client "acp" (&rest arguments))
(declare-function acp--request-sender "acp" (&rest arguments))
(declare-function acp--notification-sender "acp" (&rest arguments))
(declare-function acp--response-sender "acp" (&rest arguments))
(declare-function acp-make-session-list-request "acp" (&rest arguments))

(defconst acp-tramp--library (or load-file-name buffer-file-name)
  "Local library filename passed to the worker.")

(defun acp-tramp-call (directory function arguments callback &rest options)
  "Run trusted FUNCTION with ARGUMENTS in DIRECTORY and invoke CALLBACK.
OPTIONS are keyword arguments for `tramp-async-call'."
  (apply #'tramp-async-call directory function arguments callback
         :library acp-tramp--library options))

(defun acp-tramp-worker--required-string (args key)
  "Return string KEY from ARGS or signal an error."
  (let ((value (map-elt args key)))
    (unless (stringp value) (error "Expected string field %s" key))
    value))

(define-error 'acp-tramp-directory-required "Directory access requires approval" 'file-error)

(defun acp-tramp-worker--path (request path &optional skill-read directory)
  "Resolve PATH within REQUEST's workspace, allowing SKILL-READ roots.
DIRECTORY means PATH names a directory even if it does not exist yet.
On a root violation, report the canonical directory before file contents
are accessed or a command runs."
  (unless (and (stringp path) (not (string-empty-p path)))
    (error "Expected a nonempty file path"))
  (let ((local (if (file-remote-p path)
                   (tramp-file-name-localname (tramp-dissect-file-name path)) path)))
    (when (string-prefix-p "~" local)
      (error "Use relative or absolute paths, not home expansion")))
  (condition-case err
      (tramp-async-worker-path
       path (unless (equal (map-elt request 'scope) "host")
              (append (list default-directory)
                      (map-elt request 'allowedDirectories)
                      (when skill-read (map-elt request 'skills)))))
    (tramp-async-path-outside-roots
     (let ((true (cadr err)))
       (signal 'acp-tramp-directory-required
               (list (file-name-as-directory
                      (if (or directory (file-directory-p true)) true
                        (file-name-directory true)))))))))

(defun acp-tramp-worker--file-tool (request)
  "Execute REQUEST's file tool and return its text result."
  (let* ((tool (acp-tramp-worker--required-string request 'tool))
         (args (map-elt request 'arguments))
         (path (acp-tramp-worker--path
                request (acp-tramp-worker--required-string args 'path)
                (member tool '("tramp_read_file" "tramp_list_directory"
                               "tramp_file_truename" "tramp_file_attributes"))
                (equal tool "tramp_list_directory")))
         (common (list :path path :max-bytes (map-elt request 'fileSizeLimit)
                       :max-chars (map-elt request 'outputLimit))))
    (pcase tool
      ("tramp_file_truename" (file-local-name path))
      ("tramp_file_attributes"
       (prin1-to-string (tramp-async-worker-run 'file-attributes common)))
      ("tramp_list_directory"
       (string-join (tramp-async-worker-run 'directory-files common) "\n"))
      ("tramp_read_file"
       (tramp-async-worker-run
        'read-file (append common (list :line (or (map-elt args 'line) 1)
                                      :lines (or (map-elt args 'limit) 200)))))
      ((or "tramp_write_file" "tramp_edit_file")
       (tramp-async-worker-run
        (if (equal tool "tramp_write_file") 'write-file 'edit-file)
        (append common
                (if (equal tool "tramp_write_file")
                    (list :text (acp-tramp-worker--required-string args 'text))
                  (list :old (acp-tramp-worker--required-string args 'old)
                        :new (acp-tramp-worker--required-string args 'new)))))
       (format "Wrote %s. Existing Emacs buffers may need reverting." (file-local-name path)))
      (_ (error "Unknown file tool: %s" tool)))))

(defun acp-tramp-worker--run-command (request)
  "Run REQUEST's literal argv and return (SUCCESS . TEXT)."
  (let* ((args (map-elt request 'arguments))
         (result (tramp-async-worker-run
                  'process-file
                  (list :argv (map-elt args 'argv)
                        :cwd (acp-tramp-worker--path request (or (map-elt args 'cwd) ".") nil t)
                        :max-chars (map-elt request 'outputLimit)
                        :command-timeout (map-elt request 'commandTimeout)))))
    (cons (and (eq (plist-get result :status) 'exit) (zerop (plist-get result :exit)))
          (concat (plist-get result :output)
                  (when (plist-get result :truncated) "\n[Output truncated]")
                  (format "\nExit status: %s" (plist-get result :exit))))))

(defun acp-tramp-worker-execute (request)
  "Execute a trusted adapter REQUEST and return (SUCCESS . TEXT)."
  (let* ((result (if (equal (map-elt request 'tool) "tramp_run_command")
                     (acp-tramp-worker--run-command request)
                   (cons t (acp-tramp-worker--file-tool request))))
         (text (cdr result)) (limit (map-elt request 'outputLimit)))
    (cons (car result) (substring text 0 (min limit (length text))))))

(defun acp-tramp-worker--skill-metadata (path source)
  "Read completion metadata from remote SKILL.md at PATH and SOURCE."
  (with-temp-buffer
    (insert-file-contents path nil 0 8192)
    (let ((name (file-name-nondirectory (directory-file-name (file-name-directory path))))
          description)
      (goto-char (point-min))
      (when (looking-at "---[ \t]*$")
        (let ((end (save-excursion (forward-line) (re-search-forward "^---[ \t]*$" nil t))))
          (when end
            (when (re-search-forward "^name:[ \t]*\\(.+\\)$" end t)
              (setq name (string-trim (match-string 1) "[ \t\"']+" "[ \t\"']+")))
            (goto-char (point-min))
            (when (re-search-forward "^description:[ \t]*\\(.+\\)$" end t)
              (setq description
                    (string-trim (match-string 1) "[ \t\"']+" "[ \t\"']+"))))))
      (when (string-match-p "\\`[[:alnum:]_][[:alnum:]_:.+-]*\\'" name)
        `((name . ,name) (description . ,(or description ""))
          (path . ,path) (source . ,source))))))

(defun acp-tramp-worker-skills (roots)
  "Discover direct skill children of ROOTS; return skills and warnings."
  (let (skills warnings)
    (dolist (root roots)
      (condition-case err
          (when (file-directory-p (cdr root))
            (dolist (directory (tramp-async-worker-run
                                'directory-files (list :path (cdr root) :full t :max-entries 1000)))
              (let ((path (expand-file-name "SKILL.md" directory)))
                (when (and (file-directory-p directory) (file-regular-p path))
                  (when-let* ((skill (acp-tramp-worker--skill-metadata path (car root))))
                    (push skill skills))))))
        (file-error (push (error-message-string err) warnings))))
    (list :skills (nreverse skills) :warnings (nreverse warnings))))

(defun acp-tramp-worker--skill-content (skill)
  "Read selected remote SKILL text for SKILL, with a bounded size."
  (let* ((path (map-elt skill 'path))
         (attributes (file-attributes path)))
    (unless (and attributes (<= (file-attribute-size attributes) 65536))
      (error "Remote skill is missing or exceeds 64 KiB: %s" (map-elt skill 'name)))
    (with-temp-buffer
      (tramp-async-worker--read (file-truename path) 65536)
      (buffer-string))))

(defun acp-tramp-worker-read-skills (skills)
  "Read the contents of trusted SKILLS in order."
  (mapcar #'acp-tramp-worker--skill-content skills))

;;;; Local agents with delegated workspace tools

(defgroup acp-tramp nil
  "TRAMP workspaces for local ACP agents."
  :group 'tools)

(defcustom acp-tramp-control-directory
  (locate-user-emacs-file "acp-tramp/")
  "Local directory used to group saved sessions by remote workspace."
  :type 'directory)

(defconst acp-tramp-tool-script
  (expand-file-name "acp-tramp-tools.cjs" (file-name-directory acp-tramp--library)))

(defconst acp-tramp--read-tools
  '("tramp_read_file" "tramp_list_directory" "tramp_file_truename" "tramp_file_attributes"))

(defconst acp-tramp--mutating-tools
  '("tramp_write_file" "tramp_edit_file" "tramp_run_command"))

(defconst acp-tramp--approval-options
  [((optionId . "allow") (name . "Allow once") (kind . "allow_once"))
   ((optionId . "reject") (name . "Reject") (kind . "reject_once"))])

(defconst acp-tramp--directory-options
  [((optionId . "turn") (name . "Allow directory for this turn") (kind . "allow_once"))
   ((optionId . "session") (name . "Allow directory for this session") (kind . "allow_always"))
   ((optionId . "reject") (name . "Reject") (kind . "reject_once"))])

(cl-defstruct (acp-tramp--session (:constructor acp-tramp--session-create))
  client directory control prepare decorate request-decorator
  listener socket-directory peers session-id forked-id opening active serial grants turn-grants closed)

(defun acp-tramp--local-name (path)
  "Return the remote spelling of PATH without resolving it."
  (tramp-file-name-localname (tramp-dissect-file-name path t)))

(defun acp-tramp--emit (state key event)
  "Deliver EVENT to the ACP handlers for KEY on STATE."
  (dolist (handler (map-elt (acp-tramp--session-client state) key))
    (condition-case err
        (funcall handler event)
      (error (display-warning 'acp-tramp (error-message-string err))))))

(defun acp-tramp--update (state update)
  "Publish a workspace tool UPDATE for STATE."
  (acp-tramp--emit state :notification-handlers
                  `((method . "session/update")
                    (params . ((sessionId . ,(acp-tramp--session-session-id state))
                               (update . ,update))))))

(defun acp-tramp--cancel-peer (peer)
  "Cancel work for the local tool connection PEER."
  (when-let* ((job (process-get peer 'acp-tramp-job)))
    (process-put peer 'acp-tramp-job nil)
    (tramp-async-cancel job))
  (delete-process peer))

(defun acp-tramp--end-turn (state)
  "Release STATE's tool connections and turn-scoped grants."
  (let ((peers (acp-tramp--session-peers state)))
    (setf (acp-tramp--session-active state) nil
          (acp-tramp--session-peers state) nil
          (acp-tramp--session-turn-grants state) nil)
    (mapc #'acp-tramp--cancel-peer peers)))

(defun acp-tramp--close (state)
  "Release STATE's local endpoints and outstanding workspace jobs."
  (unless (acp-tramp--session-closed state)
    (setf (acp-tramp--session-closed state) t)
    (acp-tramp--end-turn state)
    (when-let* ((listener (acp-tramp--session-listener state)))
      (delete-process listener))
    (when-let* ((directory (acp-tramp--session-socket-directory state)))
      (delete-directory directory t))))

(defun acp-tramp--peer-live-p (state peer)
  "Return non-nil when PEER belongs to STATE's current turn."
  (and (eq (acp-tramp--session-active state) t)
       (memq peer (acp-tramp--session-peers state))
       (process-live-p peer)))

(defun acp-tramp-tool-text (text)
  "Return JSON-safe display TEXT, escaping undecodable bytes as \\xNN.
Preserve Unicode and show Emacs-only characters as explicit escapes."
  (with-temp-buffer
    (seq-doseq (char (string-to-multibyte text))
      (cond
       ((and (<= char #x10ffff) (not (<= #xd800 char #xdfff)))
        (insert-char char))
       ((eq (char-charset char) 'eight-bit)
        (insert (format "\\x%02X" (logand char #xff))))
       (t (insert (format "\\u{%X}" char)))))
    (buffer-string)))

(defun acp-tramp--reply (state peer success message)
  "Finish PEER on STATE with SUCCESS and MESSAGE."
  (when (process-live-p peer)
    (let ((id (process-get peer 'acp-tramp-id)))
      (process-put peer 'acp-tramp-permission nil)
      (when (and id (acp-tramp--peer-live-p state peer))
        (acp-tramp--update
         state `((sessionUpdate . "tool_call_update") (toolCallId . ,id)
                 (status . ,(if success "completed" "failed")))))
      (process-send-string peer
                           (concat (json-serialize
                                    `((ok . ,(if success t :false))
                                      (text . ,(acp-tramp-tool-text message)))
                                    :false-object :false)
                                   "\n"))
      (process-send-eof peer))))

(defun acp-tramp--permission (state peer description options callback)
  "Ask for DESCRIPTION with OPTIONS on STATE.
Pass the selected choice to CALLBACK while PEER remains open."
  (if (map-elt (acp-tramp--session-client state) :request-handlers)
      (let ((id (format "acp-tramp/%d" (cl-incf (acp-tramp--session-serial state)))))
        (process-put peer 'acp-tramp-permission (cons id callback))
        (acp-tramp--emit
         state :request-handlers
         `((id . ,id) (method . "session/request_permission")
           (params . ((sessionId . ,(acp-tramp--session-session-id state))
                      (toolCall . ,description) (options . ,options))))))
    (acp-tramp--reply state peer nil "Frontend has no permission handler")))

(defun acp-tramp--tool-description (peer tool args)
  "Describe TOOL and ARGS for the tool call owned by PEER."
  `((toolCallId . ,(process-get peer 'acp-tramp-id))
    (title . ,tool)
    (kind . ,(cond ((equal tool "tramp_run_command") "execute")
                   ((member tool acp-tramp--mutating-tools) "edit")
                   (t "read")))
    (status . "pending")
    (rawInput . ,args)))

(defun acp-tramp--execute (state peer tool args)
  "Submit an approved TOOL with ARGS for the live PEER on STATE."
  (when (acp-tramp--peer-live-p state peer)
    (condition-case err
        (process-put
         peer 'acp-tramp-job
         (acp-tramp-call
          (acp-tramp--session-directory state) #'acp-tramp-worker-execute
          (list `((tool . ,tool) (arguments . ,args)
                  (allowedDirectories . ,(append (acp-tramp--session-turn-grants state)
                                                 (acp-tramp--session-grants state)))
                  (fileSizeLimit . ,(* 4 1024 1024)) (outputLimit . 65536)
                  (commandTimeout . 120)))
          (lambda (result)
            (process-put peer 'acp-tramp-job nil)
            (when (acp-tramp--peer-live-p state peer)
              (let ((error-data (plist-get result :error)))
                (cond
                 ((eq (plist-get result :status) 'ok)
                  (let ((value (plist-get result :value)))
                    (acp-tramp--reply state peer (car value) (cdr value))))
                 ((and (eq (car-safe error-data) 'acp-tramp-directory-required)
                       (not (plist-get result :uncertain)))
                  (let ((directory (cadr error-data)))
                    (acp-tramp--permission
                     state peer (acp-tramp--tool-description
                                 peer "Allow directory" `((path . ,directory) (tool . ,tool)))
                     acp-tramp--directory-options
                     (lambda (choice)
                       (pcase choice
                         ("turn" (cl-pushnew directory (acp-tramp--session-turn-grants state)
                                             :test #'equal))
                         ("session" (cl-pushnew directory (acp-tramp--session-grants state)
                                                :test #'equal)))
                       (if (member choice '("turn" "session"))
                           (acp-tramp--execute state peer tool args)
                         (acp-tramp--reply state peer nil "Directory access denied"))))))
                 (t (acp-tramp--reply
                     state peer nil
                     (concat (error-message-string (or error-data '(error "Workspace job failed")))
                             (when (plist-get result :uncertain)
                               "; remote side effects may have occurred"))))))))
          :mutating (member tool acp-tramp--mutating-tools)
          :timeout (if (equal tool "tramp_run_command") 125 tramp-async-timeout)
          :lane (if (equal tool "tramp_run_command") 'commands 'files)))
      (error (acp-tramp--reply state peer nil (error-message-string err))))))

(defun acp-tramp--dispatch (state peer request)
  "Route the single REQUEST on PEER through the workspace for STATE."
  (let ((tool (map-elt request 'tool))
        (args (map-elt request 'arguments)))
    (cond
     ((not (acp-tramp--peer-live-p state peer))
      (acp-tramp--reply state peer nil "Workspace tools require an active turn"))
     ((not (member tool (append acp-tramp--read-tools acp-tramp--mutating-tools)))
      (acp-tramp--reply state peer nil "Unknown workspace tool"))
     (t
      (process-put peer 'acp-tramp-id
                   (format "acp-tramp-tool/%d" (cl-incf (acp-tramp--session-serial state))))
      (let ((description (acp-tramp--tool-description peer tool args)))
        (acp-tramp--update state `((sessionUpdate . "tool_call") ,@description))
        (if (member tool acp-tramp--mutating-tools)
            (acp-tramp--permission
             state peer description acp-tramp--approval-options
             (lambda (choice)
               (if (equal choice "allow")
                   (acp-tramp--execute state peer tool args)
                 (acp-tramp--reply state peer nil "Permission denied"))))
          (acp-tramp--execute state peer tool args)))))))

(defun acp-tramp--accept (state peer)
  "Set up a private, single-request tool connection PEER for STATE."
  (push peer (acp-tramp--session-peers state))
  (set-process-query-on-exit-flag peer nil)
  (set-process-sentinel
   peer (lambda (process _event)
          (unless (process-live-p process)
            (setf (acp-tramp--session-peers state)
                  (delq process (acp-tramp--session-peers state)))
            (when-let* ((job (process-get process 'acp-tramp-job)))
              (tramp-async-cancel job)))))
  (set-process-filter
   peer (lambda (process chunk)
          (unless (process-get process 'acp-tramp-received)
            (let ((input (concat (process-get process 'acp-tramp-input) chunk)))
              (cond
               ((> (string-bytes input) (* 8 1024 1024))
                (process-put process 'acp-tramp-received t)
                (acp-tramp--reply state process nil "Workspace tool request exceeds the size limit"))
               ((string-match "\n" input)
                (process-put process 'acp-tramp-input nil)
                (process-put process 'acp-tramp-received t)
                (condition-case err
                    (acp-tramp--dispatch
                     state process (json-parse-string (substring input 0 (match-beginning 0))
                                                     :object-type 'alist :array-type 'list))
                  (error (acp-tramp--reply state process nil (error-message-string err)))))
               (t (process-put process 'acp-tramp-input input))))))))

(defun acp-tramp--start-client (original &rest args)
  "Start a delegated ACP client locally, using ORIGINAL with ARGS."
  (let* ((client (plist-get args :client))
         (state (map-elt client :acp-tramp-session)))
    (if (not state)
        (apply original args)
      (when (acp-tramp--session-closed state)
        (user-error "The TRAMP agent connection closed. Start a new connection"))
      (let* ((default-directory (acp-tramp--session-control state))
             (socket-dir (make-temp-file "at-" t))
             (socket (expand-file-name "tool" socket-dir))
             started)
        (setf (acp-tramp--session-socket-directory state) socket-dir)
        (unwind-protect
            (progn
              (make-directory default-directory t)
              (unless (file-regular-p acp-tramp-tool-script)
                (error "The acp-tramp tool script is missing"))
              (setf (acp-tramp--session-listener state)
                    (make-network-process
                     :name "acp-tramp-tools" :family 'local :server t :service socket
                     :coding 'utf-8-unix :noquery t
                     :log (lambda (_listener peer _message)
                            (if (eq (acp-tramp--session-active state) t)
                                (acp-tramp--accept state peer)
                              (delete-process peer)))))
              (map-put! client :environment-variables
                        (append (list (concat "ACP_TRAMP_SOCKET=" socket)
                                      (concat "ACP_TRAMP_WORKSPACE="
                                              (acp-tramp--local-name
                                               (acp-tramp--session-directory state))))
                                (map-elt client :environment-variables)))
              (when-let* ((prepare (acp-tramp--session-prepare state)))
                (funcall prepare client socket-dir))
              (prog1 (apply original args)
                (let* ((process (map-elt client :process))
                       (sentinel (process-sentinel process)))
                  (set-process-sentinel
                   process (lambda (child event)
                             (unwind-protect (funcall sentinel child event)
                               (unless (process-live-p child) (acp-tramp--close state))))))
                (setq started t)))
          (unless started (acp-tramp--close state)))))))

(defun acp-tramp-with-parameter (request key value)
  "Return REQUEST with its KEY parameter set to VALUE."
  (let ((copy (copy-tree request)))
    (cons (cons :params (cons (cons key value)
                             (assq-delete-all key (map-elt copy :params))))
          (assq-delete-all :params copy))))

(defun acp-tramp-mcp-server (state)
  "Return the ACP stdio MCP server definition for STATE's workspace."
  (let ((socket (expand-file-name "tool" (acp-tramp--session-socket-directory state)))
        (workspace (acp-tramp--local-name (acp-tramp--session-directory state)))
        (node (or (executable-find "node") (user-error "Install Node.js for TRAMP workspace tools"))))
    `((name . "tramp_workspace") (command . ,node) (args . [,acp-tramp-tool-script])
      (env . [((name . "ACP_TRAMP_SOCKET") (value . ,socket))
              ((name . "ACP_TRAMP_WORKSPACE") (value . ,workspace))]))))

(defun acp-tramp--prepare-request (state request)
  "Translate REQUEST to STATE's local control process."
  (when-let* ((decorate (acp-tramp--session-request-decorator state)))
    (setq request (or (funcall decorate request) request)))
  (let ((method (map-elt request :method)))
    (when (equal method "initialize")
      (let ((capabilities (copy-tree (map-nested-elt request '(:params clientCapabilities)))))
        (setq capabilities
              (append '((fs . ((readTextFile . :false) (writeTextFile . :false)))
                        (terminal . :false))
                      (assq-delete-all 'terminal (assq-delete-all 'fs capabilities))))
        (setq request (acp-tramp-with-parameter request 'clientCapabilities capabilities))))
    (when (member method '("session/new" "session/load" "session/resume" "session/fork" "session/list"))
      (when-let* ((cwd (map-nested-elt request '(:params cwd))))
        (unless (equal (file-name-as-directory cwd) (acp-tramp--session-directory state))
          (user-error "ACP session directory differs from the TRAMP workspace")))
      (setq request (acp-tramp-with-parameter
                     request 'cwd (directory-file-name (acp-tramp--session-control state))))
      (unless (equal method "session/list")
        (setq request (acp-tramp-with-parameter request 'mcpServers []))
        (when (map-contains-key (map-elt request :params) 'additionalDirectories)
          (setq request (acp-tramp-with-parameter request 'additionalDirectories []))))
      (when-let* ((decorate (acp-tramp--session-decorate state)))
        (setq request (funcall decorate state request))))
    request))

(defun acp-tramp--workspace-session-p (state entry)
  "Whether saved session ENTRY belongs to STATE's control directory."
  (let ((cwd (map-elt entry 'cwd))
        (control (acp-tramp--session-control state)))
    (and (stringp cwd) (file-name-absolute-p cwd) (not (file-remote-p cwd))
         (or (equal (file-name-as-directory cwd) control)
             (file-equal-p cwd control)))))

(defun acp-tramp--translate-session-list (state result)
  "Filter RESULT to STATE's workspace and restore its TRAMP directory."
  (when (map-contains-key result 'sessions)
    (map-put! result 'sessions
              (vconcat
               (seq-keep (lambda (entry)
                           (when (acp-tramp--workspace-session-p state entry)
                             (cons (cons 'cwd (acp-tramp--session-directory state))
                                   (assq-delete-all 'cwd entry))))
                         (map-elt result 'sessions)))))
  result)

(defun acp-tramp--check-saved-session (state id buffer send fail)
  "Call SEND when session ID belongs to STATE, or call FAIL.
Read the agent's history asynchronously in BUFFER."
  (if (and (stringp id) (equal id (acp-tramp--session-forked-id state)))
      (funcall send)
    (cl-labels ((find-session
                 (cursor seen)
                 (acp--request-sender
                  :client (acp-tramp--session-client state) :buffer buffer
                  :request (acp-make-session-list-request :cwd (acp-tramp--session-control state)
                                                          :cursor cursor)
                  :on-failure fail
                  :on-success
                  (lambda (result)
                    (let ((next (map-elt result 'nextCursor)))
                      (cond
                       ((seq-some (lambda (entry)
                                    (and (equal id (map-elt entry 'sessionId))
                                         (acp-tramp--workspace-session-p state entry)))
                                  (map-elt result 'sessions))
                        (funcall send))
                       ((and (stringp next) (not (member next seen)))
                        (find-session next (cons next seen)))
                       (t (funcall fail '((message . "Session does not belong to this TRAMP workspace"))))))))))
      (find-session nil nil))))

(cl-defun acp-tramp--request (&key client request buffer on-success on-failure sync)
  "Send a request using CLIENT's TRAMP session."
  (let* ((state (map-elt client :acp-tramp-session))
         (method (map-elt request :method))
         (prompt (equal method "session/prompt"))
         (fork (equal method "session/fork"))
         (session-op (member method '("session/new" "session/load" "session/resume" "session/fork")))
         (session (map-nested-elt request '(:params sessionId)))
         started opening
         (fail (lambda (err &optional raw)
                 (when started (acp-tramp--end-turn state))
                 (when opening (setf (acp-tramp--session-opening state) nil))
                 (when on-failure
                   (let ((maximum (cdr (func-arity on-failure))))
                     (if (or (eq maximum 'many) (>= maximum 2))
                         (funcall on-failure err raw)
                       (funcall on-failure err)))))))
    (condition-case err
        (progn
          (when sync (user-error "TRAMP agent requests must be asynchronous"))
          (when (or prompt session-op)
            (when (acp-tramp--session-active state)
              (user-error "The previous TRAMP turn is still active")))
          (when (and session-op (or (acp-tramp--session-opening state)
                                   (acp-tramp--session-session-id state)))
            (user-error "Start a new ACP connection for another TRAMP session"))
          (let ((request (acp-tramp--prepare-request state request)))
            (when session-op
              (setf (acp-tramp--session-opening state) t)
              (setq opening t))
            (when prompt
              (unless (and (stringp session) (equal session (acp-tramp--session-session-id state)))
                (user-error "Unknown TRAMP session"))
              (setf (acp-tramp--session-active state) t)
              (setq started t))
            (let ((send
                   (lambda ()
                     (acp--request-sender
                      :client client :request request :buffer buffer :on-failure fail
                      :on-success
                      (lambda (result)
                        (when started (acp-tramp--end-turn state))
                        (when session-op
                          (setf (acp-tramp--session-opening state) nil)
                          (if fork
                              (setf (acp-tramp--session-forked-id state) (map-elt result 'sessionId))
                            (setf (acp-tramp--session-session-id state) (or (map-elt result 'sessionId) session)
                                  (acp-tramp--session-grants state) nil)))
                        (when (equal method "session/list")
                          (acp-tramp--translate-session-list state result))
                        (when on-success (funcall on-success result)))))))
              (if (and session-op (not (equal method "session/new")))
                  (progn
                    (unless (and (stringp session) (not (string-empty-p session)))
                      (user-error "Expected a saved session ID"))
                    (acp-tramp--check-saved-session state session buffer send fail))
                (funcall send)))))
      (error (funcall fail `((message . ,(error-message-string err))) nil)))))

(cl-defun acp-tramp--notification (&key client notification sync)
  "Handle cancellation of workspace jobs before forwarding NOTIFICATION."
  (let ((state (map-elt client :acp-tramp-session)))
    (when (and (equal (map-elt notification :method) "session/cancel")
               (acp-tramp--session-active state)
               (equal (map-nested-elt notification '(:params sessionId))
                      (acp-tramp--session-session-id state)))
      (acp-tramp--end-turn state)
      (setf (acp-tramp--session-active state) 'cancelling))
    (acp--notification-sender :client client :notification notification :sync sync)))

(cl-defun acp-tramp--response (&key client response)
  "Consume local tool approvals and pass other ACP responses through."
  (let ((state (map-elt client :acp-tramp-session))
        (id (map-elt response :request-id)))
    (if (and (stringp id) (string-prefix-p "acp-tramp/" id))
        (when-let* ((peer (seq-find (lambda (candidate)
                                    (equal id (car (process-get candidate 'acp-tramp-permission))))
                                  (acp-tramp--session-peers state)))
                    ((acp-tramp--peer-live-p state peer))
                    (approve (cdr (process-get peer 'acp-tramp-permission))))
          (process-put peer 'acp-tramp-permission nil)
          (funcall approve (when (equal (map-nested-elt response '(:result outcome outcome)) "selected")
                             (map-nested-elt response '(:result outcome optionId)))))
      (acp--response-sender :client client :response response))))

(defun acp-tramp-delegate-client (client provider prepare decorate)
  "Use CLIENT's local agent for its TRAMP workspace.
PROVIDER separates control directories by agent.  PREPARE optionally
configures CLIENT with the private socket directory before startup.
DECORATE optionally configures requests after workspace path translation.
The agent must expose the shared workspace tools and disable its native
workspace tools for this connection."
  (require 'acp)
  (let* ((buffer (map-elt client :context-buffer))
         (directory (file-name-as-directory (buffer-local-value 'default-directory buffer)))
         (default-directory temporary-file-directory)
         (control (expand-file-name
                   (secure-hash 'sha256 (prin1-to-string (list provider directory)))
                   acp-tramp-control-directory)))
    (unless (and (file-remote-p directory) (not (file-remote-p control)))
      (user-error "Expected a TRAMP workspace and a local control directory"))
    (unless (advice-member-p #'acp-tramp--start-client 'acp--start-client)
      (advice-add 'acp--start-client :around #'acp-tramp--start-client))
    ;; The control directory is created when the frontend starts the client,
    ;; so inspecting a client factory leaves no connection behind.
    (let ((state (acp-tramp--session-create
                  :directory directory :control (file-name-as-directory control)
                  :prepare prepare :decorate decorate :serial 0
                  :request-decorator (map-elt client :outgoing-request-decorator))))
      (push (cons :acp-tramp-session state) client)
      (setf (acp-tramp--session-client state) client))
    (map-put! client :outgoing-request-decorator nil)
    (map-put! client :request-sender #'acp-tramp--request)
    (map-put! client :notification-sender #'acp-tramp--notification)
    (map-put! client :response-sender #'acp-tramp--response)
    client))

(provide 'acp-tramp)
;;; acp-tramp.el ends here
