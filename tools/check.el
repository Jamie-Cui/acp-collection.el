;;; check.el --- Offline package checks -*- lexical-binding: t; no-byte-compile: t; -*-
;;; Commentary:
;; Use installed dependencies, without loading the user's initialization.
;; EXTRA_LOAD_PATH accepts path-separated dependency checkout directories.
;;; Code:
(require 'package)
(require 'subr-x)
(setq package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("melpa" . "https://melpa.org/packages/")))
(when-let* ((directory (getenv "ELPA_DIR")))
  (setq package-user-dir (expand-file-name directory)
        package-gnupghome-dir (expand-file-name "gnupg" package-user-dir)))
(package-initialize)
(require 'cl-lib)
(require 'bytecomp)
(require 'ert)
(defconst package-check-root
  (expand-file-name "../" (file-name-directory load-file-name)))
(defconst package-check-main-file
  (expand-file-name "acp-collection.el" package-check-root))
;; These packages currently expose their entry libraries at checkout roots.
(dolist (name '(ecss ebox))
  (when-let* ((descriptor (cadr (assq name package-alist))))
    (add-to-list 'load-path (package-desc-dir descriptor))))
(dolist (directory (split-string (or (getenv "EXTRA_LOAD_PATH") "") path-separator t))
  (add-to-list 'load-path (expand-file-name directory)))
(dolist (directory '("tools" "test" "."))
  (add-to-list 'load-path (expand-file-name directory package-check-root)))
(setq load-prefer-newer t)

(defun package-check-requirements ()
  "Return the hard dependencies declared by the package entry point."
  (with-temp-buffer
    (insert-file-contents package-check-main-file)
    (package-desc-reqs (package-buffer-info))))

(defun package-check-refresh-archives ()
  "Refresh package indexes, failing if any archive is unavailable."
  (package-refresh-contents)
  (dolist (archive package-archives)
    (let ((index (format "archives/%s/archive-contents" (car archive))))
      (unless (file-readable-p (expand-file-name index package-user-dir))
        (error "No index downloaded for %s" (car archive))))))

(defun package-check-install-dependencies (&rest extra)
  "Install the declared runtime requirements and each package in EXTRA."
  (package-check-refresh-archives)
  (dolist (requirement (append (package-check-requirements) (mapcar #'list extra)))
    (let ((name (car requirement)) (minimum (cadr requirement)))
      (unless (package-installed-p name minimum)
        (if (eq name 'emacs)
            (error "Emacs %s or newer is required" (package-version-join minimum))
          (package-install name))
        (unless (package-installed-p name minimum)
          (error "Cannot satisfy the requirement for %s %s"
                 name (package-version-join minimum)))))))

(defun package-check-install-ci-dependencies ()
  "Install runtime dependencies and the dependencies used by CI checks."
  (package-check-install-dependencies 'envrc 'apheleia 'dired-subtree 'agent-shell 'package-lint))

(defun package-check-dependency-report ()
  "Print the archive versions of direct requirements and return success."
  (let ((satisfied t))
    (princ "package\tminimum\tcandidate\tsource\tstatus\n")
    (dolist (requirement (package-check-requirements))
      (pcase-let* ((`(,name ,minimum) requirement)
                   (is-emacs (eq name 'emacs))
                   (descriptor (cadr (assq name package-archive-contents)))
                   (candidate (if is-emacs (version-to-list emacs-version)
                                (and descriptor (package-desc-version descriptor))))
                   (status (cond ((null candidate) "unavailable")
                                 ((version-list-< candidate minimum) "minimum-unavailable")
                                 ((or is-emacs (equal candidate minimum)) "satisfied")
                                 (t "newer-available"))))
        (when (member status '("unavailable" "minimum-unavailable"))
          (setq satisfied nil))
        (princ (format "%s\t%s\t%s\t%s\t%s\n" name
                       (package-version-join minimum)
                       (if candidate (package-version-join candidate) "-")
                       (cond (is-emacs "runtime")
                             (descriptor (package-desc-archive descriptor))
                             (t "-"))
                       status))))
    satisfied))

(defun package-check-dependencies ()
  "Report whether fresh package indexes satisfy the package requirements."
  (let* ((package-user-dir (make-temp-file "acp-collection-elpa-" t))
         (package-gnupghome-dir (expand-file-name "gnupg" package-user-dir))
         (package-archive-contents nil)
         (status (unwind-protect
                     (progn
                       (package-check-refresh-archives)
                       (if (package-check-dependency-report) 0 1))
                   (delete-directory package-user-dir t))))
    (kill-emacs status)))

(defun package-check-files ()
  "Return library sources, excluding generated package files."
  (seq-remove (lambda (file) (string-match-p "-\\(?:autoloads\\|pkg\\)[.]el\\'" file))
              (directory-files package-check-root t "[.]el$")))
(defun package-check-compile ()
  "Byte-compile libraries to a temporary directory."
  (let* ((output (make-temp-file "package-compile-" t))
         (byte-compile-dest-file-function
          (lambda (file) (expand-file-name (concat (file-name-nondirectory file) "c") output)))
         (byte-compile-error-on-warn t))
    (unwind-protect
        (dolist (file (package-check-files))
          (unless (byte-compile-file file) (error "Compilation failed: %s" file)))
      (delete-directory output t))))
(defun package-check-lint ()
  "Check library metadata with package-lint."
  (require 'package-lint)
  (require 'acp-collection-package-lint)
  (let (failed)
    (dolist (file (package-check-files))
      (with-temp-buffer
        (insert-file-contents file)
        (setq buffer-file-name file)
        (emacs-lisp-mode)
        (setq-local package-lint-main-file package-check-main-file)
        (when-let* ((issues (package-lint-buffer)))
          (message "%s: %S" file issues)
          (when (seq-some (lambda (issue) (eq (nth 2 issue) 'error)) issues)
            (setq failed t)))))
    (when failed (error "Package lint reported diagnostics"))))
(defun package-check-load-tests ()
  "Load the checkout's test suites once."
  (dolist (file (directory-files (expand-file-name "test" package-check-root) t "-test[.]el$"))
    (unless (featurep (intern (file-name-base file)))
      (load file nil t t))))

(defun package-check-run-tests ()
  "Run ERT and return its statistics with an isolated Emacs data directory."
  (let ((user-emacs-directory
         (file-name-as-directory (make-temp-file "acp-collection-ert-" t))))
    (unwind-protect
        (progn
          (package-check-load-tests)
          (ert-run-tests-batch t))
      (delete-directory user-emacs-directory t))))

(defun package-check-test ()
  "Run the checkout's ERT suites."
  (kill-emacs (if (zerop (ert-stats-completed-unexpected (package-check-run-tests))) 0 1)))
;;; check.el ends here
