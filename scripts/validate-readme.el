;;; validate-readme.el --- CI validator and README e2e test runner -*- lexical-binding: t; -*-

;;; Commentary:

;; Validates ob-purescript.el (check-parens, warning-free byte-compile),
;; runs the ERT test suite, and executes every runnable PureScript block
;; in README.org to verify end-to-end behavior.

;;; Code:

(require 'bytecomp)
(require 'ert)
(require 'org)
(require 'ob-core)
(require 'seq)
(require 'subr-x)

(defconst ob-purescript-ci-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the ob-purescript repository.")

(defun ob-purescript-ci--check-parens (files)
  "Verify balanced parentheses in FILES under `ob-purescript-ci-root'."
  (seq-map
   (lambda (file)
     (let ((path (expand-file-name file ob-purescript-ci-root)))
       (with-temp-buffer
         (insert-file-contents path)
         (check-parens))
       file))
   files))

(defun ob-purescript-ci--byte-compile (file)
  "Byte-compile FILE with warnings treated as errors, then remove the `.elc'."
  (let* ((path (expand-file-name file ob-purescript-ci-root))
         (elc (concat path "c"))
         (byte-compile-error-on-warn t))
    (unwind-protect
        (unless (byte-compile-file path)
          (error "Byte-compilation failed for %s" path))
      (when (file-exists-p elc)
        (delete-file elc)))))

(defun ob-purescript-ci--run-ert ()
  "Run the ob-purescript ERT suite and return a summary plist.
Signals an error if any test fails."
  (load (expand-file-name "ob-purescript.el" ob-purescript-ci-root) nil t)
  (load (expand-file-name "ob-purescript-test.el" ob-purescript-ci-root) nil t)
  (let* ((stats (ert-run-tests-batch "^ob-purescript-test-"))
         (total (ert-stats-total stats))
         (passed (ert-stats-completed-expected stats))
         (failed (ert-stats-completed-unexpected stats)))
    (when (> failed 0)
      (error "ERT suite failed: %d/%d tests failed" failed total))
    (list :total total :passed passed :failed failed)))

(defun ob-purescript-ci--block-skipped-p (params)
  "Return non-nil if Org Babel PARAMS disable evaluation."
  (member (cdr (assq :eval params)) '("no" "never" "no-export")))

(defun ob-purescript-ci--validate-readme (readme-path)
  "Execute all runnable PureScript blocks in README-PATH.
Returns a list of result plists; signals an error if any block fails or
returns nil."
  (with-temp-buffer
    (insert-file-contents readme-path)
    (org-mode)
    (let ((org-confirm-babel-evaluate nil)
          (results nil)
          (failures nil))
      (org-babel-map-src-blocks nil
        (when (member lang '("purescript" "purs"))
          (let* ((info (org-babel-get-src-block-info 'no-eval))
                 (params (nth 2 info))
                 (line (line-number-at-pos)))
            (unless (ob-purescript-ci--block-skipped-p params)
              (condition-case err
                  (let ((res (org-babel-execute-src-block)))
                    (if (null res)
                        (push (list :line line :error "returned nil") failures)
                      (push (list :line line
                                  :result (string-trim (format "%s" res)))
                            results)))
                (error
                 (push (list :line line :error (error-message-string err))
                       failures)))))))
      (when failures
        (error "README validation failed: %S" (nreverse failures)))
      (nreverse results))))

(defun ob-purescript-ci-run ()
  "Run full validation: check-parens, byte-compile, ERT, and README e2e."
  (add-to-list 'load-path ob-purescript-ci-root)
  (ob-purescript-ci--check-parens
   '("ob-purescript.el" "ob-purescript-test.el" "scripts/validate-readme.el"))
  (ob-purescript-ci--byte-compile "ob-purescript.el")
  (let ((ert-summary (ob-purescript-ci--run-ert))
        (readme-results
         (ob-purescript-ci--validate-readme
          (expand-file-name "README.org" ob-purescript-ci-root))))
    (list :status 'ok
          :ert ert-summary
          :readme-blocks (length readme-results)
          :readme-results readme-results)))

(provide 'validate-readme)
;;; validate-readme.el ends here
