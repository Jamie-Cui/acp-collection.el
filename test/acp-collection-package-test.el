;;; acp-collection-package-test.el --- Package load boundaries -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'agy-acp)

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
                          (list "--eval" "(setq load-prefer-newer t)"
                                "--eval" (prin1-to-string form))))))
      (ert-info ((buffer-string)) (should (zerop status))))))

(ert-deftest acp-collection-loads-the-adapters-without-activating-frontends ()
  (acp-collection-package-test--eval
   '(progn
      (require 'acp-collection)
      (dolist (factory '(codex-acp-make-client claude-acp-make-client
                         dsh-acp-make-client pi-acp-make-client agy-acp-make-client))
        (unless (fboundp factory) (error "Missing client factory %s" factory)))
      (dolist (command '(acp-agent-shell-start-codex acp-agent-shell-start-claude
                         acp-agent-shell-start-dsh acp-agent-shell-start-pi
                         acp-agent-shell-start-agy
                         tramp-async-files-find-file))
        (unless (commandp command) (error "Missing command %s" command)))
      (when (or (featurep 'agent-shell) (featurep 'agent-chat)
                (featurep 'tramp-async-files) (featurep 'dired-aux)
                acp-agent-shell-codex-mode (process-list))
        (error "Loading acp-collection activated an integration")))))

(ert-deftest acp-collection-agy-client-uses-local-buffer-and-custom-command ()
  (with-temp-buffer
    (let ((default-directory temporary-file-directory)
          (agy-acp-command '("/example/bin/agy" "acp" "--sandbox")))
      (let ((client (agy-acp-make-client)))
        (should (eq (map-elt client :context-buffer) (current-buffer)))
        (should (equal (map-elt client :command) "/example/bin/agy"))
        (should (equal (map-elt client :command-params) '("acp" "--sandbox")))))))

(ert-deftest acp-collection-agy-quota-adapts-model-groups-and-windows ()
  (let* ((reset "2026-12-07T00:00:00Z")
         (gemini `((name . "Gemini Models")
                   (buckets . (((id . "gemini-weekly") (window . "weekly")
                                (remaining_fraction . 0.25)
                                (reset_time . ,reset))
                               ((id . "gemini-5h") (window . "5h")
                                (remaining_fraction . 0.75))))))
         (other '((name . "Claude and GPT models")
                  (buckets . (((id . "3p-weekly") (window . "weekly")
                               (remaining_fraction . 0))))))
         (response
          `((status . "SUCCESS")
            (command . ((name . "usage") (data . ((groups . (,gemini ,other))))))))
         (snapshot (agy-acp--quota-snapshot response)))
    (should (equal (map-nested-elt snapshot '(rateLimits limitId)) "gemini"))
    (should (equal (map-nested-elt snapshot '(rateLimits limitName)) "Gemini Models"))
    (should (= (map-nested-elt snapshot '(rateLimits primary windowDurationMins)) 300))
    (should (= (map-nested-elt snapshot '(rateLimits primary usedPercent)) 25))
    (should (= (map-nested-elt snapshot '(rateLimits secondary windowDurationMins)) 10080))
    (should (= (map-nested-elt snapshot '(rateLimits secondary usedPercent)) 75))
    (should (= (map-nested-elt snapshot '(rateLimits secondary resetsAt))
               (float-time (date-to-time reset))))
    (should (= (map-nested-elt snapshot '(rateLimitsByLimitId "3p" secondary usedPercent)) 100))
    (dolist (case '(("Gemini 4 Neon" . "gemini")
                    ("Orchestrator (Carbon)" . "gemini")
                    ("Claude Opus 5.5" . "3p")
                    ("gpt-oss-120b" . "3p")
                    ("unknown-model")))
      (should (equal (agy-acp--quota-group-for-model (car case)) (cdr case))))
    (should-not (agy-acp--quota-snapshot '((status . "ERROR"))))))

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
