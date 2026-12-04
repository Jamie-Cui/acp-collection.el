;;; acp-collection.el --- Local ACP agents with TRAMP workspace support -*- lexical-binding: t -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; Version: 0.1.0
;; URL: https://github.com/Jamie-Cui/acp-collection.el
;; Keywords: tools, processes
;; Package-Requires: ((emacs "30.1") (acp "0.17.1") (async "1.9.9"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; ACP clients for Codex, Claude Code, DeepSeek Harness, Pi, and Antigravity
;; CLI.  Use a client factory from an ACP frontend or an
;; `acp-agent-shell-start-*' command from your project.

;;; Code:

(require 'codex-acp)
(require 'claude-acp)
(require 'dsh-acp)
(require 'pi-acp)
(require 'agy-acp)
(require 'acp-agent-shell)

(provide 'acp-collection)
;;; acp-collection.el ends here
