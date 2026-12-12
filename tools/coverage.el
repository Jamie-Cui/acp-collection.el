;;; coverage.el --- Batch coverage report -*- lexical-binding: t; no-byte-compile: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Instrument the package libraries and report ERT coverage as TSV.

;;; Code:

(require 'testcover)

(defun acp-collection-coverage--after (_before index value)
  "Record that the form at INDEX returned VALUE."
  ;; Count executed forms. Testcover's constant-value check can fail on
  ;; mutable objects that the regular ERT suite deliberately changes.
  (aset testcover-vector index 'edebug-ok-coverage)
  value)

(defun acp-collection-coverage--skip-frame (index frame next-frame)
  "Skip the Testcover wrapper at INDEX between FRAME and NEXT-FRAME."
  ;; Edebug's own hook skips its default wrapper, but not Testcover's.
  (when (and (eq (nth 1 next-frame) 'testcover-enter)
             (interpreted-function-p (nth 1 frame))
             (null (aref (nth 1 frame) 0)))
    (let ((skip 1))
      (while (eq (nth 1 (backtrace-frame index 'called-interactively-p)) 'edebug-enter)
        (cl-incf skip)
        (cl-incf index))
      skip)))

(defun acp-collection-coverage--counts (definitions)
  "Return the number of instrumented and covered forms in DEFINITIONS."
  (let ((forms 0) (covered 0))
    (dolist (definition definitions)
      (let ((coverage (get (car definition) 'edebug-coverage)))
        (when (vectorp coverage)
          (cl-incf forms (length coverage))
          (cl-incf covered (cl-count 'edebug-ok-coverage coverage)))))
    (list forms covered)))

(defun acp-collection-coverage--insert-row (file forms covered)
  "Insert a coverage report row for FILE with FORMS and COVERED counts."
  (insert (format "%s\t%d\t%d\t%d\t%.2f\n"
                  file forms covered (- forms covered)
                  (if (zerop forms) 100.0 (/ (* 100.0 covered) forms)))))

(defun acp-collection-coverage-batch ()
  "Run ERT with instrumented package libraries and write the coverage report."
  (let ((directory (expand-file-name (or (getenv "COVERAGE_DIR") "coverage")
                                    package-check-root))
        (edebug-behavior-alist
         (cons '(testcover testcover-enter testcover-before acp-collection-coverage--after)
               edebug-behavior-alist))
        (called-interactively-p-functions
         (cons #'acp-collection-coverage--skip-frame called-interactively-p-functions))
        instruments)
    (cl-letf (((symbol-function 'message) #'ignore))
      (dolist (file (package-check-files))
        (testcover-start file)
        (push (cons (file-name-nondirectory file) edebug-form-data) instruments)))
    (let ((stats (package-check-run-tests))
          (total 0)
          (covered-total 0)
          (report (expand-file-name "testcover-summary.tsv" directory)))
      (make-directory directory t)
      (with-temp-file report
        (insert "file\tforms\tcovered\tmissed\tpercent\n")
        (dolist (entry (nreverse instruments))
          (pcase-let ((`(,forms ,covered) (acp-collection-coverage--counts (cdr entry))))
            (cl-incf total forms)
            (cl-incf covered-total covered)
            (acp-collection-coverage--insert-row (car entry) forms covered)))
        (acp-collection-coverage--insert-row "TOTAL" total covered-total))
      (message "Coverage report written to %s" report)
      (kill-emacs (if (and (> total 0) (zerop (ert-stats-completed-unexpected stats))) 0 1)))))

;;; coverage.el ends here
