;;; build-docs.el --- Export the README for GitHub Pages -*- lexical-binding: t; no-byte-compile: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Build an HTML page from the same documentation shown on GitHub.

;;; Code:

(require 'ox-html)

(defconst acp-collection-docs-root
  (expand-file-name ".." (file-name-directory load-file-name)))

(defun acp-collection-build-docs ()
  "Export README.org to index.html under SITE_DIR."
  (let* ((default-directory acp-collection-docs-root)
         (directory (expand-file-name (or (getenv "SITE_DIR") "_site")))
         (source-url "https://github.com/Jamie-Cui/acp-collection.el/blob/main/")
         (org-export-use-babel nil)
         (org-html-htmlize-output-type nil)
         (org-html-postamble nil))
    (make-directory directory t)
    (with-temp-buffer
      (insert-file-contents "README.org")
      (goto-char (point-min))
      (insert "#+title: acp-collection\n")
      (while (re-search-forward "\\[\\[file:\\([^]\n]+\\)\\]" nil t)
        (replace-match (concat "[[" source-url "\\1]") t))
      (org-mode)
      (org-export-to-file 'html (expand-file-name "index.html" directory)))))

;;; build-docs.el ends here
