;;; agy-acp.el --- Antigravity CLI client for ACP frontends -*- lexical-binding: t -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; URL: https://github.com/Jamie-Cui/acp-collection.el
;; Keywords: tools, processes
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Use `agy-acp-make-client' with an ACP frontend in a local or TRAMP project.
;; The frontend starts Antigravity CLI's ACP server on its first request.

;;; Code:

(require 'acp)
(require 'acp-tramp)

(defgroup agy-acp nil
  "Antigravity CLI integration for ACP frontends."
  :group 'tools)

(defcustom agy-acp-command '("agy" "acp")
  "Executable and arguments for Antigravity CLI ACP over stdio.
The executable can be a command on `exec-path' or an absolute path."
  :type '(cons (string :tag "Executable") (repeat :tag "Arguments" string))
  :group 'agy-acp)

(defun agy-acp--quota-window (bucket minutes)
  "Convert agy BUCKET to a quota window of MINUTES."
  (let ((remaining (map-elt bucket 'remaining_fraction))
        (reset (map-elt bucket 'reset_time)))
    (when (and (numberp remaining) (<= 0 remaining 1))
      `((usedPercent . ,(- 100 (* 100 remaining)))
        (windowDurationMins . ,minutes)
        ,@(when-let* (((stringp reset))
                     (time (ignore-errors (date-to-time reset))))
            `((resetsAt . ,(float-time time))))))))

(defun agy-acp--quota-group-for-model (model)
  "Return the agy quota group ID for MODEL's name or ID."
  (when (stringp model)
    (let ((model (downcase model)))
      (cond ((or (string-prefix-p "gemini" model)
                 (string-prefix-p "orchestrator" model))
             "gemini")
            ((or (string-prefix-p "claude" model)
                 (string-prefix-p "gpt" model))
             "3p")))))

(defun agy-acp--quota-snapshot (response)
  "Convert a successful agy usage RESPONSE to an account quota snapshot."
  (when (and (equal (map-elt response 'status) "SUCCESS")
             (equal (map-nested-elt response '(command name)) "usage"))
    (let (limits)
      (dolist (group (map-nested-elt response '(command data groups)))
        (let* ((name (map-elt group 'name))
               (buckets (map-elt group 'buckets))
               (short-bucket (seq-find (lambda (bucket) (equal (map-elt bucket 'window) "5h"))
                                       buckets))
               (weekly-bucket (seq-find (lambda (bucket) (equal (map-elt bucket 'window) "weekly"))
                                        buckets))
               (bucket-id (or (map-elt weekly-bucket 'id) (map-elt short-bucket 'id)))
               (id (if (and (stringp bucket-id)
                            (string-match "\\`\\(.+\\)-\\(?:weekly\\|5h\\)\\'" bucket-id))
                       (match-string 1 bucket-id)
                     name))
               (short (agy-acp--quota-window short-bucket 300))
               (weekly (agy-acp--quota-window weekly-bucket 10080)))
          (when (and (stringp id) (or short weekly))
            (push (cons id `((limitId . ,id) (limitName . ,name)
                              (primary . ,short) (secondary . ,weekly)))
                  limits))))
      (when limits
        (setq limits (nreverse limits))
        `((rateLimits . ,(cdar limits)) (rateLimitsByLimitId . ,limits))))))

(defun agy-acp--read-quota (command success failure)
  "Run local usage COMMAND and deliver a snapshot to SUCCESS or FAILURE."
  (let ((default-directory temporary-file-directory)
        (stdout (generate-new-buffer " *agy usage*"))
        (stderr (generate-new-buffer " *agy usage stderr*"))
        process timer)
    (condition-case err
        (progn
          (setq process
                (make-process
                 :name "agy-usage" :command command :buffer stdout :stderr stderr
                 :connection-type 'pipe :coding 'utf-8-unix :noquery t
                 :sentinel
                 (lambda (child _event)
                   (when (memq (process-status child) '(exit signal))
                     (when timer (cancel-timer timer))
                     (let ((snapshot
                            (and (zerop (process-exit-status child))
                                 (buffer-live-p stdout)
                                 (with-current-buffer stdout
                                   (goto-char (point-min))
                                   (ignore-errors
                                     (agy-acp--quota-snapshot
                                      (json-parse-buffer :object-type 'alist :array-type 'list)))))))
                       (kill-buffer stdout)
                       (kill-buffer stderr)
                       (if snapshot
                           (funcall success snapshot)
                         (funcall failure '((message . "agy usage returned no quota data")))))))))
          (setq timer (run-at-time 15 nil (lambda ()
                                           (when (process-live-p process)
                                             (delete-process process))))))
      (file-error
       (kill-buffer stdout)
       (kill-buffer stderr)
       (funcall failure `((message . ,(error-message-string err))))))))

(defun agy-acp--quota-reader (argv)
  "Return a quota reader for the executable and options in ARGV."
  ;; The usage subcommand uses CLI defaults and has no ACP profile flags.
  (unless (seq-some (lambda (arg)
                     (member (car (split-string arg "="))
                             '("--gemini-dir" "--gemini_dir"
                               "--app-data-dir" "--app_data_dir" "--cli_dir_name"
                               "--cloud_code_endpoint" "--use_stubby_auth")))
                   (cdr argv))
    (let ((command (list (car argv) "usage" "--json")))
      (lambda (_client success failure)
        (agy-acp--read-quota command success failure)))))

(defun agy-acp--make-client (buffer make-client)
  "Use MAKE-CLIENT to configure an Antigravity ACP client for BUFFER."
  (with-current-buffer buffer
    (let* ((client (funcall make-client :context-buffer buffer
                            :command (car agy-acp-command)
                            :command-params (cdr agy-acp-command)))
           (reader (agy-acp--quota-reader agy-acp-command)))
      (if reader
          (append (list (cons :account-quota-reader reader)
                        (cons :account-quota-group-for-model #'agy-acp--quota-group-for-model))
                  client)
        client))))

(defconst agy-acp--workspace-agent "emacs-tramp-workspace"
  "Name of the generated agent in the local control directory.")

(defun agy-acp--prepare-workspace (client _socket-directory)
  "Configure CLIENT to use a TRAMP-only agent in its local control directory."
  (let* ((state (map-elt client :acp-tramp-session))
         (directory (expand-file-name ".agents/agents/" (acp-tramp--session-control state)))
         (definition (expand-file-name (concat agy-acp--workspace-agent ".md") directory)))
    (make-directory directory t)
    ;; The name is stable for saved sessions.  Concurrent processes may read
    ;; the definition while another connection starts.
    (let ((temporary (make-temp-file (expand-file-name ".agent-" directory))))
      (unwind-protect
          (progn
            (write-region
             (concat "---\nname: " agy-acp--workspace-agent "\n"
                     "description: Work in a remote project through Emacs TRAMP.\n"
                     "mainAgent: true\nsubagent: false\n"
                     "inheritCustomizations: false\ninheritMcp: false\n"
                     "tools: [send_message]\n---\n"
                     "Use the tramp_workspace MCP tools for all project files and commands. "
                     "The project is on a remote host. Use remote paths and working directories.\n")
             nil temporary nil 'silent)
            (rename-file temporary definition t))
        (when (file-exists-p temporary) (delete-file temporary))))
    (map-put! client :command-params
              (append (map-elt client :command-params)
                      (list "--agent" agy-acp--workspace-agent
                            "--include-default-customizations=false")))))

(defun agy-acp--workspace-request (state request)
  "Attach the shared workspace tools to an Antigravity session on STATE."
  (if (equal (map-elt request :method) "session/list")
      request
    (acp-tramp-with-parameter request 'mcpServers
                             (vector (acp-tramp-mcp-server state)))))

(defun agy-acp-use-tramp (client)
  "Route CLIENT's workspace tools through Emacs."
  (acp-tramp-delegate-client client 'agy #'agy-acp--prepare-workspace
                             #'agy-acp--workspace-request))

;;;###autoload
(defun agy-acp-make-client (&optional buffer)
  "Return a local Antigravity ACP client for conversation BUFFER.
BUFFER defaults to the current buffer.  TRAMP projects delegate file and
command operations to Emacs."
  (let* ((buffer (or buffer (current-buffer)))
         (client (agy-acp--make-client buffer #'acp-make-client)))
    (if (file-remote-p (buffer-local-value 'default-directory buffer))
        (agy-acp-use-tramp client)
      client)))

(provide 'agy-acp)
;;; agy-acp.el ends here
