;;; dsh-acp.el --- DeepSeek Harness client for ACP frontends -*- lexical-binding: t -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; URL: https://github.com/Jamie-Cui/acp-collection.el
;; Keywords: tools, processes
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Use `dsh-acp-make-client' as a client factory for local or TRAMP projects.
;; The frontend starts the DeepSeek Harness ACP process on its first request.
;; The acp-agent-shell library provides the optional Agent Shell integration.

;;; Code:

(require 'acp)
(require 'acp-tramp)

(defgroup dsh-acp nil
  "DeepSeek Harness integration for ACP frontends."
  :group 'tools)

(defcustom dsh-acp-command '("dsh" "--profile" "acp")
  "Executable and arguments for DeepSeek Harness ACP over stdio.
The executable can be a command on `exec-path' or an absolute path."
  :type '(cons (string :tag "Executable") (repeat :tag "Arguments" string))
  :group 'dsh-acp)

(defun dsh-acp--prepare-workspace (client directory)
  "Set up CLIENT's temporary DSH tool overlay in DIRECTORY."
  (let ((argv (map-elt client :command-params))
        (plugin (expand-file-name "workspace.mjs" directory))
        (patch (expand-file-name "workspace.yml" directory)))
    (unless (equal (car (last argv 2)) "--profile")
      (user-error "DSH TRAMP requires a command with --profile NAME"))
    (write-region (format "import bridge from %s;\nexport default bridge.dshPlugin;\n"
                          (json-serialize acp-tramp-tool-script))
                  nil plugin nil 'silent)
    (write-region (json-serialize `[((insert . [((id . "emacs-tramp-workspace")
                                                  (name . ,plugin))]))])
                  nil patch nil 'silent)
    (map-put! client :command-params (append argv (list "--patch" patch)))))

(defun dsh-acp-use-tramp (client)
  "Route CLIENT's workspace tools through Emacs."
  (acp-tramp-delegate-client client 'dsh #'dsh-acp--prepare-workspace nil))

;;;###autoload
(defun dsh-acp-make-client (&optional buffer)
  "Return a local DSH ACP client for conversation BUFFER.
BUFFER defaults to the current buffer.  TRAMP projects delegate file and
command operations to Emacs."
  (let* ((buffer (or buffer (current-buffer)))
         (client (acp-make-client :context-buffer buffer
                                  :command (car dsh-acp-command)
                                  :command-params (cdr dsh-acp-command))))
    (if (file-remote-p (buffer-local-value 'default-directory buffer))
        (dsh-acp-use-tramp client)
      client)))

;;;###autoload
(autoload 'dsh-acp-agent-shell-make-config "acp-agent-shell"
  "Return an Agent Shell configuration for DSH.")

;;;###autoload
(autoload 'dsh-acp-agent-shell-start "acp-agent-shell"
  "Start a DSH conversation in Agent Shell." t)

(provide 'dsh-acp)
;;; dsh-acp.el ends here
