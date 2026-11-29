;;; pi-acp.el --- Pi coding agent client for ACP frontends -*- lexical-binding: t -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; URL: https://github.com/Jamie-Cui/acp-collection.el
;; Keywords: tools, processes
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Use `pi-acp-make-client' as a client factory for local or TRAMP projects.
;; The frontend starts the Pi ACP adapter on its first request.

;;; Code:

(require 'acp)
(require 'acp-tramp)

(defgroup pi-acp nil
  "Pi coding agent integration for ACP frontends."
  :group 'tools)

(defcustom pi-acp-command '("pi-acp")
  "Executable and arguments for the Pi ACP adapter.
The executable can be a command on `exec-path' or an absolute path."
  :type '(cons (string :tag "Executable") (repeat :tag "Arguments" string))
  :group 'pi-acp)

(defcustom pi-acp-tramp-program "pi"
  "Local Pi executable used by pi-acp for TRAMP projects."
  :type 'string
  :group 'pi-acp)

(defun pi-acp--prepare-workspace (client directory)
  "Configure CLIENT to start Pi with the workspace extension from DIRECTORY."
  (let ((node (or (executable-find "node") (user-error "Install Node.js for Pi TRAMP tools")))
        (program (or (executable-find pi-acp-tramp-program)
                     (user-error "Install the local Pi executable")))
        (extension (expand-file-name "workspace.ts" directory))
        (launcher (expand-file-name "pi" directory)))
    (write-region (format "import bridge from %s;\nexport default bridge.registerPi;\n"
                          (json-serialize acp-tramp-tool-script))
                  nil extension nil 'silent)
    (write-region (format "#!%s\nrequire(%s).launchPi(%s, %s, process.argv.slice(2));\n"
                          node (json-serialize acp-tramp-tool-script)
                          (json-serialize program) (json-serialize extension))
                  nil launcher nil 'silent)
    (set-file-modes launcher #o700)
    (map-put! client :environment-variables
              (cons (concat "PI_ACP_PI_COMMAND=" launcher)
                    (map-elt client :environment-variables)))))

(defun pi-acp-use-tramp (client)
  "Route CLIENT's workspace tools through Emacs."
  (acp-tramp-delegate-client client 'pi #'pi-acp--prepare-workspace nil))

;;;###autoload
(defun pi-acp-make-client (&optional buffer)
  "Return a local Pi ACP client for conversation BUFFER.
BUFFER defaults to the current buffer.  TRAMP projects delegate file and
command operations to Emacs."
  (let* ((buffer (or buffer (current-buffer)))
         (client (acp-make-client :context-buffer buffer
                                  :command (car pi-acp-command)
                                  :command-params (cdr pi-acp-command))))
    (if (file-remote-p (buffer-local-value 'default-directory buffer))
        (pi-acp-use-tramp client)
      client)))

(provide 'pi-acp)
;;; pi-acp.el ends here
