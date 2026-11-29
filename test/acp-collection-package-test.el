;;; acp-collection-package-test.el --- Package load boundaries -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'cl-lib)

(defconst acp-collection-package-test--root
  (expand-file-name "../" (file-name-directory load-file-name)))

(defun acp-collection-package-test--eval (form)
  "Evaluate FORM in a fresh Emacs with the checkout and its dependencies."
  (with-temp-buffer
    (let ((status
           (apply #'call-process
                  (expand-file-name invocation-name invocation-directory) nil t nil
                  "-Q" "--batch"
                  (append (cl-mapcan (lambda (directory) (list "-L" directory))
                                     (list acp-collection-package-test--root
                                           (file-name-directory (locate-library "acp"))
                                           (file-name-directory (locate-library "async"))))
                          (list "--eval" (prin1-to-string form))))))
      (ert-info ((buffer-string)) (should (zerop status))))))

(ert-deftest acp-collection-loads-the-adapters-without-activating-frontends ()
  (acp-collection-package-test--eval
   '(progn
      (require 'acp-collection)
      (dolist (factory '(codex-acp-make-client claude-acp-make-client
                         dsh-acp-make-client pi-acp-make-client))
        (unless (fboundp factory) (error "Missing client factory %s" factory)))
      (dolist (command '(acp-agent-shell-start-codex acp-agent-shell-start-claude
                         acp-agent-shell-start-dsh acp-agent-shell-start-pi
                         tramp-async-files-find-file))
        (unless (commandp command) (error "Missing command %s" command)))
      (when (or (featurep 'agent-shell) (featurep 'agent-chat)
                (featurep 'tramp-async-files) (featurep 'dired-aux)
                acp-agent-shell-codex-mode (process-list))
        (error "Loading acp-collection activated an integration")))))

(ert-deftest acp-collection-tramp-core-unloads-without-loading-interactive-files ()
  (acp-collection-package-test--eval
   '(progn
      (require 'tramp-async)
      (unload-feature 'tramp-async t)
      (when (or (featurep 'tramp-async-files) (featurep 'dired-aux))
        (error "Unloading core loaded interactive integration")))))

(ert-deftest acp-collection-legacy-codex-integration-resolves-without-frontend ()
  (acp-collection-package-test--eval
   '(progn
      (require 'acp-agent-shell)
      (when (or (featurep 'agent-shell) (featurep 'codex-acp)
                (featurep 'dsh-acp) acp-agent-shell-codex-mode)
        (error "Optional integration was activated on load"))
      (require 'codex-acp-agent-shell)
      (unless (eq (indirect-function 'codex-acp-agent-shell-start)
                  (indirect-function 'acp-agent-shell-start-codex))
        (error "Legacy command did not resolve to the shared integration"))
      (unload-feature 'codex-acp-agent-shell t))))

(provide 'acp-collection-package-test)
;;; acp-collection-package-test.el ends here
