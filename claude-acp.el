;;; claude-acp.el --- Claude Code client for ACP frontends -*- lexical-binding: t -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; URL: https://github.com/Jamie-Cui/acp-collection.el
;; Keywords: tools, processes
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Use `claude-acp-make-client' as a client factory for local or TRAMP projects.
;; The frontend starts the Claude Agent ACP adapter on its first request.

;;; Code:

(require 'acp)
(require 'acp-tramp)

(defgroup claude-acp nil
  "Claude Code integration for ACP frontends."
  :group 'tools)

(defcustom claude-acp-command '("claude-agent-acp")
  "Executable and arguments for the Claude Agent ACP adapter.
The executable can be a command on `exec-path' or an absolute path."
  :type '(cons (string :tag "Executable") (repeat :tag "Arguments" string))
  :group 'claude-acp)

(defun claude-acp--workspace-request (state request)
  "Give a Claude session on STATE the TRAMP workspace tools."
  (if (equal (map-elt request :method) "session/list")
      request
    (let* ((socket (expand-file-name "tool" (acp-tramp--session-socket-directory state)))
           (workspace (acp-tramp--local-name (acp-tramp--session-directory state)))
           (node (or (executable-find "node") (user-error "Install Node.js for Claude TRAMP tools")))
           (server `((name . "tramp_workspace") (command . ,node)
                     (args . [,acp-tramp-tool-script])
                     (env . [((name . "ACP_TRAMP_SOCKET") (value . ,socket))
                             ((name . "ACP_TRAMP_WORKSPACE") (value . ,workspace))])))
           (instruction (format "The project is %s on a remote host. Use the tramp_workspace tools for project files and commands." workspace))
           (thinking (map-nested-elt request '(:params _meta claudeCode options thinking)))
           (allowed (vconcat (mapcar (lambda (name) (concat "mcp__tramp_workspace__" name))
                                     (append acp-tramp--read-tools acp-tramp--mutating-tools))))
           (metadata `((systemPrompt . ((append . ,instruction)))
                       (disableBuiltInTools . t)
                       (claudeCode . ((options . ((tools . []) (strictMcpConfig . t)
                                                  (settingSources . ["user"])
                                                  (plugins . []) (allowedTools . ,allowed)
                                                  ,@(when thinking `((thinking . ,thinking))))))))))
      (acp-tramp-with-parameter
       (acp-tramp-with-parameter request 'mcpServers (vector server)) '_meta metadata))))

(defun claude-acp-use-tramp (client)
  "Route CLIENT's workspace tools through Emacs."
  (acp-tramp-delegate-client client 'claude nil #'claude-acp--workspace-request))

;;;###autoload
(defun claude-acp-make-client (&optional buffer)
  "Return a local Claude ACP client for conversation BUFFER.
BUFFER defaults to the current buffer.  TRAMP projects delegate file and
command operations to Emacs."
  (let* ((buffer (or buffer (current-buffer)))
         (client (acp-make-client :context-buffer buffer
                                  :command (car claude-acp-command)
                                  :command-params (cdr claude-acp-command))))
    (if (file-remote-p (buffer-local-value 'default-directory buffer))
        (claude-acp-use-tramp client)
      client)))

(provide 'claude-acp)
;;; claude-acp.el ends here
