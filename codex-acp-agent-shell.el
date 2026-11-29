;;; codex-acp-agent-shell.el --- Compatibility entry for ACP Agent Shell -*- lexical-binding: t -*-

;; Copyright (C) 2026 Jamie Cui
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Existing Codex configurations can load this feature from acp-collection.

;;; Code:

;;;###autoload
(autoload 'codex-acp-agent-shell-make-config "acp-agent-shell"
  "Return an Agent Shell configuration for the Codex adapter.")

;;;###autoload
(autoload 'codex-acp-agent-shell-mode "acp-agent-shell"
  "Register the Codex Emacs agent in Agent Shell." t)

;;;###autoload
(autoload 'codex-acp-agent-shell-start "acp-agent-shell"
  "Start a Codex conversation in Agent Shell." t)

(require 'codex-acp)
(require 'acp-agent-shell)

(provide 'codex-acp-agent-shell)
;;; codex-acp-agent-shell.el ends here
