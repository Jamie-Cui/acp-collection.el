;;; acp-collection-package-lint.el --- Prefixes used by package checks -*- lexical-binding: t; no-byte-compile: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Share the collection's adapter prefixes between the local and MELPA checks.

;;; Code:

(with-eval-after-load 'package-lint
  (add-to-list 'package-lint--allowed-prefix-mappings
               '("acp-collection" "codex-acp" "claude-acp" "dsh-acp" "pi-acp" "agy-acp"
                 "acp-agent-shell" "acp-image" "acp-tramp" "tramp-async")))

(provide 'acp-collection-package-lint)
;;; acp-collection-package-lint.el ends here
