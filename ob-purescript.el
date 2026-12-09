;;; ob-purescript.el --- Org Babel functions for PureScript evaluation -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Gavin Jaeger-Freeborn
;; Keywords: literate programming, reproducible research, purescript, org
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (org "9.5"))

;;; Commentary:

;; Org Babel support for evaluating PureScript source code blocks using
;; Iris (recommended, fast incremental compiler) or Spago + Node.js.
;;
;; Key features:
;; - Dependency management via `:deps' header argument (e.g. `:deps arrays maybe'
;;   or `:deps '(arrays maybe)').
;; - Content-addressed workspace caching in `ob-purescript-cache-dir' so blocks
;;   sharing the same dependencies reuse `spago.lock', `.spago/', and `output/'.
;; - Support for running inside an existing Spago project via `:dir'.
;; - Auto-wrapping of snippets in `module Main where' and `main :: Effect Unit',
;;   with `:results output' (default) and `:results value' (`logShow') modes.
;; - Multi-block module composition via `:use' and Org `:var' bindings.

;;; Code:

(require 'cl-lib)
(require 'ob)
(require 'ob-eval)
(require 'ob-ref)
(require 'org-element)
(require 'subr-x)

(defgroup ob-purescript nil
  "Org Babel support for PureScript."
  :group 'org-babel
  :prefix "ob-purescript-")

(defcustom ob-purescript-runner 'auto
  "Build and execution tool for PureScript blocks.
`auto' prefers `iris' when available, falling back to `spago'."
  :type '(choice (const :tag "Auto (prefer iris)" auto)
                 (const :tag "Iris" iris)
                 (const :tag "Spago + Node" spago))
  :group 'ob-purescript)

(defcustom ob-purescript-iris-executable "iris"
  "Path or name of the `iris' executable."
  :type 'string
  :group 'ob-purescript)

(defcustom ob-purescript-spago-executable "spago"
  "Path or name of the `spago' executable."
  :type 'string
  :group 'ob-purescript)

(defcustom ob-purescript-node-executable "node"
  "Path or name of the `node' executable (used with the `spago' runner)."
  :type 'string
  :group 'ob-purescript)

(defcustom ob-purescript-cache-dir
  (expand-file-name
   "ob-purescript"
   (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Directory used to cache generated Spago/Iris workspaces."
  :type 'directory
  :group 'ob-purescript)

(defcustom ob-purescript-default-deps '("console" "effect" "prelude")
  "Default Spago dependencies included in every cached workspace."
  :type '(repeat string)
  :group 'ob-purescript)

(defcustom ob-purescript-package-set nil
  "Registry package set version (e.g. \"85.6.0\") for generated workspaces.
When nil, the latest version supported by `iris new' is detected once
and cached."
  :type '(choice (const :tag "Auto-detect" nil)
                 (string :tag "Registry version"))
  :group 'ob-purescript)

(defcustom ob-purescript-auto-wrap-main t
  "When non-nil, wrap snippets lacking `main' in `main :: Effect Unit'."
  :type 'boolean
  :group 'ob-purescript)

(defcustom ob-purescript-default-imports
  '("Prelude"
    "Effect (Effect)"
    "Effect.Console (log, logShow)")
  "Default imports prepended when auto-wrapping a PureScript snippet."
  :type '(repeat string)
  :group 'ob-purescript)

(defvar org-babel-default-header-args:purescript
  '((:results . "output"))
  "Default header arguments for PureScript source blocks.")

(defvar org-babel-header-args:purescript
  '((deps . :any)
    (imports . :any)
    (main . ((yes no)))
    (module . :any)
    (package-set . :any)
    (runner . ((auto iris spago)))
    (use . :any))
  "PureScript-specific Org Babel header arguments.")

(defvar ob-purescript--detected-package-set nil
  "Cached registry package set version discovered via `iris new'.")

;;;###autoload
(add-to-list 'org-src-lang-modes '("purescript" . purescript))
;;;###autoload
(add-to-list 'org-src-lang-modes '("purs" . purescript))
;;;###autoload
(add-to-list 'org-babel-tangle-lang-exts '("purescript" . "purs"))
;;;###autoload
(add-to-list 'org-babel-tangle-lang-exts '("purs" . "purs"))

(defun ob-purescript--resolve-runner (&optional param-runner)
  "Return the effective runner symbol (`iris' or `spago').
PARAM-RUNNER overrides `ob-purescript-runner' when non-nil."
  (let ((choice (cond
                 ((null param-runner) ob-purescript-runner)
                 ((symbolp param-runner) param-runner)
                 ((stringp param-runner) (intern param-runner))
                 (t ob-purescript-runner))))
    (pcase choice
      ('iris 'iris)
      ('spago 'spago)
      (_ (if (executable-find ob-purescript-iris-executable)
             'iris
           'spago)))))

(defun ob-purescript--parse-list-arg (arg)
  "Normalize header argument ARG into a list of strings.
Accepts a string (whitespace/comma-separated), a symbol, or a list."
  (cond
   ((null arg) nil)
   ((stringp arg)
    (split-string arg "[ \t\n,]+" t))
   ((symbolp arg)
    (list (symbol-name arg)))
   ((listp arg)
    (mapcar (lambda (x)
              (cond
               ((stringp x) x)
               ((symbolp x) (symbol-name x))
               (t (format "%s" x))))
            arg))
   (t (list (format "%s" arg)))))

(defun ob-purescript--parse-imports-arg (arg)
  "Normalize `:imports' header argument ARG into a list of module import specs."
  (let ((raw (cond
              ((null arg) nil)
              ((stringp arg)
               (split-string arg "[;\n]+" t "[ \t]+"))
              ((symbolp arg)
               (list (symbol-name arg)))
              ((listp arg)
               (mapcar (lambda (x) (if (symbolp x) (symbol-name x) (format "%s" x)))
                       arg))
              (t (list (format "%s" arg))))))
    (mapcar (lambda (imp)
              (string-trim (replace-regexp-in-string "\\`import[ \t]+" "" imp)))
            raw)))

(defun ob-purescript--normalize-deps (deps-arg)
  "Return a sorted, deduplicated list of Spago dependency names for DEPS-ARG."
  (sort (delete-dups
         (append (copy-sequence ob-purescript-default-deps)
                 (ob-purescript--parse-list-arg deps-arg)))
        #'string<))

(defun ob-purescript--extract-registry-version (yaml-text)
  "Extract the registry package set version string from YAML-TEXT, or nil."
  (when (string-match "registry:[ \t]*\\([0-9]+\\.[0-9]+\\.[0-9]+\\)" yaml-text)
    (match-string 1 yaml-text)))

(defun ob-purescript--detect-package-set (runner)
  "Detect a valid PureScript registry package set version using RUNNER."
  (or ob-purescript-package-set
      ob-purescript--detected-package-set
      (let* ((tmp-root (make-temp-file "ob-ps-detect-" t))
             (probe-dir (expand-file-name "ob-ps-probe" tmp-root)))
        (unwind-protect
            (progn
              (make-directory probe-dir t)
              (let ((default-directory probe-dir))
                (if (eq runner 'iris)
                    (call-process ob-purescript-iris-executable nil nil nil "new")
                  (call-process ob-purescript-spago-executable nil nil nil "init")))
              (let ((yaml-file (expand-file-name "spago.yaml" probe-dir)))
                (if (file-exists-p yaml-file)
                    (let ((ver (ob-purescript--extract-registry-version
                                (with-temp-buffer
                                  (insert-file-contents yaml-file)
                                  (buffer-string)))))
                      (setq ob-purescript--detected-package-set (or ver "85.6.0")))
                  (error "ob-purescript: failed to detect package set with %s" runner))))
          (delete-directory tmp-root t)))))

(defun ob-purescript--generate-spago-yaml (pkg-name deps package-set)
  "Generate `spago.yaml' contents for PKG-NAME, DEPS, and PACKAGE-SET."
  (concat
   "package:\n"
   (format "  name: %s\n" pkg-name)
   "  dependencies:\n"
   (mapconcat (lambda (d) (format "    - %s" d)) deps "\n")
   "\n"
   "workspace:\n"
   "  packageSet:\n"
   (format "    registry: %s\n" package-set)))

(defun ob-purescript--workspace-key (deps package-set)
  "Compute a Spago package / cache directory name for DEPS and PACKAGE-SET."
  (let ((hash (substring
               (secure-hash 'sha256
                            (format "%s:%s" package-set (string-join deps ",")))
               0 12)))
    (format "ob-ps-%s" hash)))

(defun ob-purescript--ensure-workspace (deps package-set)
  "Ensure a cached Spago workspace exists for DEPS and PACKAGE-SET.
Returns the workspace directory path."
  (let* ((pkg-name (ob-purescript--workspace-key deps package-set))
         (dir (expand-file-name pkg-name ob-purescript-cache-dir))
         (yaml-file (expand-file-name "spago.yaml" dir))
         (src-dir (expand-file-name "src" dir)))
    (make-directory src-dir t)
    (unless (file-exists-p yaml-file)
      (with-temp-file yaml-file
        (insert (ob-purescript--generate-spago-yaml pkg-name deps package-set))))
    dir))

(defun ob-purescript--clean-src-dir (dir)
  "Remove `.purs' files under DIR/src so stale modules do not break compilation."
  (let ((src-dir (expand-file-name "src" dir)))
    (when (file-directory-p src-dir)
      (dolist (f (directory-files-recursively src-dir "\\.purs\\'"))
        (delete-file f)))))

(defun ob-purescript--escape-string (str)
  "Escape STR as a PureScript string literal."
  (let ((s (replace-regexp-in-string "\\\\" "\\\\\\\\" str)))
    (setq s (replace-regexp-in-string "\"" "\\\\\"" s))
    (setq s (replace-regexp-in-string "\n" "\\\\n" s))
    (setq s (replace-regexp-in-string "\r" "\\\\r" s))
    (setq s (replace-regexp-in-string "\t" "\\\\t" s))
    (concat "\"" s "\"")))

(defun ob-purescript--infer-element-type (items)
  "Infer homogeneous PureScript element type for list ITEMS."
  (cond
   ((null items) "String")
   ((cl-every #'integerp items) "Int")
   ((cl-every #'numberp items) "Number")
   (t "String")))

(defun ob-purescript--format-scalar (val elem-type)
  "Format scalar VAL as PureScript expression of ELEM-TYPE."
  (pcase elem-type
    ("Int" (number-to-string val))
    ("Number" (if (integerp val)
                  (format "%d.0" val)
                (number-to-string val)))
    (_ (ob-purescript--escape-string (format "%s" val)))))

(defun ob-purescript--var-to-purescript (name val)
  "Convert Org Babel variable NAME with value VAL to a PureScript binding."
  (let ((ident (if (and (stringp name) (> (length name) 0))
                   (concat (downcase (substring name 0 1)) (substring name 1))
                 (format "%s" name))))
    (cond
     ((integerp val)
      (format "%s :: Int\n%s = %d" ident ident val))
     ((floatp val)
      (format "%s :: Number\n%s = %s" ident ident (number-to-string val)))
     ((stringp val)
      (format "%s :: String\n%s = %s" ident ident (ob-purescript--escape-string val)))
     ((listp val)
      (if (and val (listp (car val)))
          ;; 2D table
          (let* ((flat (apply #'append val))
                 (elem-type (ob-purescript--infer-element-type flat))
                 (rows (mapconcat
                        (lambda (row)
                          (concat "["
                                  (mapconcat
                                   (lambda (cell)
                                     (ob-purescript--format-scalar cell elem-type))
                                   row ", ")
                                  "]"))
                        val ", ")))
            (format "%s :: Array (Array %s)\n%s = [%s]" ident elem-type ident rows))
        ;; 1D list
        (let* ((elem-type (ob-purescript--infer-element-type val))
               (elems (mapconcat
                       (lambda (item)
                         (ob-purescript--format-scalar item elem-type))
                       val ", ")))
          (format "%s :: Array %s\n%s = [%s]" ident elem-type ident elems))))
     (t
      (format "%s :: String\n%s = %s"
              ident ident (ob-purescript--escape-string (format "%s" val)))))))

(defun ob-purescript--format-vars (params)
  "Format all `:var' entries in PARAMS as top-level PureScript bindings."
  (let ((vars (org-babel--get-vars params)))
    (when vars
      (mapconcat (lambda (pair)
                   (ob-purescript--var-to-purescript
                    (symbol-name (car pair))
                    (cdr pair)))
                 vars
                 "\n\n"))))

(defun ob-purescript--split-leading-imports (body)
  "Split BODY into (IMPORTS . REST) where IMPORTS are leading import lines."
  (let ((lines (split-string body "\n"))
        (imports nil)
        (rest nil)
        (in-header t))
    (dolist (line lines)
      (cond
       ((and in-header (string-match-p "^[ \t]*import[ \t]+" line))
        (push (string-trim line) imports))
       ((and in-header (string-match-p "^[ \t]*$" line))
        (when imports (push "" imports)))
       (t
        (setq in-header nil)
        (push line rest))))
    (cons (string-trim (string-join (nreverse imports) "\n"))
          (string-trim (string-join (nreverse rest) "\n")))))

(defun ob-purescript--indent-lines (text spaces)
  "Indent every non-empty line in TEXT by SPACES spaces."
  (let ((pad (make-string spaces ?\s)))
    (mapconcat (lambda (line)
                 (if (string-empty-p (string-trim-right line))
                     ""
                   (concat pad line)))
               (split-string text "\n")
               "\n")))

(defun ob-purescript--prepare-source (body params module-name)
  "Prepare full PureScript source for MODULE-NAME from BODY and PARAMS."
  (let* ((main-arg (cdr (assq :main params)))
         (wrap-main (cond
                     ((equal main-arg "no") nil)
                     ((equal main-arg "yes") t)
                     (t ob-purescript-auto-wrap-main)))
         (result-params (cdr (assq :result-params params)))
         (value-mode (and (member "value" result-params)
                          (not (member "output" result-params))))
         (extra-imports (ob-purescript--parse-imports-arg (cdr (assq :imports params))))
         (var-defs (ob-purescript--format-vars params))
         (has-module (string-match-p "^[ \t]*module[ \t]+" body))
         (has-main (string-match-p "^[ \t]*main[ \t]*\\(::\\|=\\)" body)))
    (cond
     ;; Complete module provided by user
     ((and has-module (or has-main (not wrap-main)))
      (concat body
              (when var-defs (concat "\n\n" var-defs))
              "\n"))
     ;; User defined `main' (or disabled wrapping) without `module' header
     ((or has-main (not wrap-main))
      (let* ((split (ob-purescript--split-leading-imports body))
             (user-imports (car split))
             (rest (cdr split))
             (default-imps
              (cl-remove-if
               (lambda (imp)
                 (let ((mod (car (split-string imp "[ \t(]+"))))
                   (string-match-p (concat "^import[ \t]+" (regexp-quote mod) "\\b")
                                   user-imports)))
               ob-purescript-default-imports))
             (all-imports (append (mapcar (lambda (i) (concat "import " i)) default-imps)
                                  (mapcar (lambda (i) (concat "import " i)) extra-imports)
                                  (unless (string-empty-p user-imports)
                                    (list user-imports)))))
        (concat (format "module %s where\n\n" module-name)
                (string-join all-imports "\n")
                "\n\n"
                rest
                (when var-defs (concat "\n\n" var-defs))
                "\n")))
     ;; Auto-wrap snippet in `main :: Effect Unit'
     (t
      (let* ((split (ob-purescript--split-leading-imports body))
             (user-imports (car split))
             (rest (cdr split))
             (default-imps
              (cl-remove-if
               (lambda (imp)
                 (let ((mod (car (split-string imp "[ \t(]+"))))
                   (string-match-p (concat "^import[ \t]+" (regexp-quote mod) "\\b")
                                   user-imports)))
               ob-purescript-default-imports))
             (all-imports (append (mapcar (lambda (i) (concat "import " i)) default-imps)
                                  (mapcar (lambda (i) (concat "import " i)) extra-imports)
                                  (unless (string-empty-p user-imports)
                                    (list user-imports))))
             (main-block
              (if value-mode
                  (format "main :: Effect Unit\nmain = logShow (\n%s\n)"
                          (ob-purescript--indent-lines rest 2))
                (format "main :: Effect Unit\nmain = do\n%s"
                        (ob-purescript--indent-lines rest 2)))))
        (concat (format "module %s where\n\n" module-name)
                (string-join all-imports "\n")
                "\n\n"
                (when var-defs (concat var-defs "\n\n"))
                main-block
                "\n"))))))

(defun ob-purescript--block-contents (block-name)
  "Return the body of named Org source block BLOCK-NAME."
  (cond
   ((org-babel-find-named-block block-name)
    (save-excursion
      (org-babel-goto-named-src-block block-name)
      (org-element-property :value (org-element-at-point))))
   ((nth 2 (assoc-string block-name org-babel-library-of-babel)))
   (t
    (error "ob-purescript: referenced `:use' block `%s' not found" block-name))))

(defun ob-purescript--module-to-path (root module-name)
  "Return the `.purs' file path under ROOT/src for MODULE-NAME."
  (let ((rel (concat (replace-regexp-in-string "\\." "/" module-name) ".purs")))
    (expand-file-name rel (expand-file-name "src" root))))

(defun ob-purescript--write-use-modules (dir use-arg)
  "Write Org blocks listed in USE-ARG as PureScript modules under DIR/src.
Returns a list of written file paths."
  (let ((blocks (ob-purescript--parse-list-arg use-arg))
        (written nil))
    (dolist (block-name blocks)
      (let* ((contents (ob-purescript--block-contents block-name))
             (mod-name (if (string-match "^[ \t]*module[ \t]+\\([A-Z][A-Za-z0-9_.]*\\)" contents)
                           (match-string 1 contents)
                         (concat (upcase (substring block-name 0 1))
                                 (substring block-name 1))))
             (final-src (if (string-match-p "^[ \t]*module[ \t]+" contents)
                            contents
                          (format "module %s where\n\n%s\n" mod-name contents)))
             (path (ob-purescript--module-to-path dir mod-name)))
        (make-directory (file-name-directory path) t)
        (with-temp-file path
          (insert final-src))
        (push path written)))
    (nreverse written)))

(defun ob-purescript--run-process (program args)
  "Run PROGRAM with ARGS synchronously in `default-directory'.
Returns a plist (:exit INT :stdout STRING :stderr STRING)."
  (let ((stderr-file (make-temp-file "ob-ps-err-")))
    (unwind-protect
        (with-temp-buffer
          (let ((exit-code
                 (apply #'call-process program nil (list t stderr-file) nil args)))
            (list :exit exit-code
                  :stdout (buffer-string)
                  :stderr (with-temp-buffer
                            (insert-file-contents stderr-file)
                            (buffer-string)))))
      (when (file-exists-p stderr-file)
        (delete-file stderr-file)))))

(defun ob-purescript--execute-in-dir (dir module-name runner cmdline)
  "Build and run MODULE-NAME in DIR using RUNNER and optional CMDLINE args.
Returns stdout string on success, or signals error notification and returns nil."
  (let ((default-directory dir)
        (extra-args (when cmdline (split-string-and-unquote cmdline))))
    (pcase runner
      ('iris
       (let* ((args (append (list "run" "--quiet" "--color" "never"
                                  "--main" module-name)
                            (when extra-args (cons "--" extra-args))))
              (res (ob-purescript--run-process ob-purescript-iris-executable args)))
         (if (zerop (plist-get res :exit))
             (plist-get res :stdout)
           (org-babel-eval-error-notify
            (plist-get res :exit)
            (concat (plist-get res :stdout) (plist-get res :stderr)))
           nil)))
      ('spago
       (let ((build-res (ob-purescript--run-process
                         ob-purescript-spago-executable '("build"))))
         (if (not (zerop (plist-get build-res :exit)))
             (progn
               (org-babel-eval-error-notify
                (plist-get build-res :exit)
                (concat (plist-get build-res :stdout)
                        (plist-get build-res :stderr)))
               nil)
           (let* ((entry (format "./output/%s/index.js" module-name))
                  (js (format "import { main } from %S; main();" entry))
                  (node-args (append (list "--input-type=module" "-e" js)
                                     (when extra-args (cons "--" extra-args))))
                  (run-res (ob-purescript--run-process
                            ob-purescript-node-executable node-args)))
             (if (zerop (plist-get run-res :exit))
                 (plist-get run-res :stdout)
               (org-babel-eval-error-notify
                (plist-get run-res :exit)
                (concat (plist-get run-res :stdout)
                        (plist-get run-res :stderr)))
               nil))))))))

(defun ob-purescript--existing-project-dir (params)
  "Return expanded `:dir' from PARAMS if it contains a `spago.yaml', else nil."
  (when-let* ((dir (cdr (assq :dir params)))
              (expanded (expand-file-name dir))
              ((file-exists-p (expand-file-name "spago.yaml" expanded))))
    expanded))

;;;###autoload
(defun org-babel-execute:purescript (body params)
  "Execute a block of PureScript BODY with Org Babel PARAMS."
  (let* ((runner (ob-purescript--resolve-runner (cdr (assq :runner params))))
         (existing-dir (ob-purescript--existing-project-dir params))
         (module-name (or (cdr (assq :module params))
                          (if existing-dir "OrgBabelMain" "Main")))
         (cmdline (cdr (assq :cmdline params)))
         (use-arg (cdr (assq :use params)))
         (source (ob-purescript--prepare-source body params module-name))
         (dir (if existing-dir
                  existing-dir
                (let ((deps (ob-purescript--normalize-deps (cdr (assq :deps params))))
                      (pkg-set (or (cdr (assq :package-set params))
                                   (ob-purescript--detect-package-set runner))))
                  (ob-purescript--ensure-workspace deps pkg-set))))
         (main-file (ob-purescript--module-to-path dir module-name))
         (written-use-files nil))
    (unwind-protect
        (progn
          (unless existing-dir
            (ob-purescript--clean-src-dir dir))
          (when use-arg
            (setq written-use-files
                  (ob-purescript--write-use-modules dir use-arg)))
          (make-directory (file-name-directory main-file) t)
          (with-temp-file main-file
            (insert source))
          (let ((output (ob-purescript--execute-in-dir dir module-name runner cmdline)))
            (when output
              (org-babel-result-cond (cdr (assq :result-params params))
                output
                (org-babel-read (string-trim-right output) t)))))
      ;; When running inside a user's existing project, remove temporary files we wrote.
      (when existing-dir
        (when (file-exists-p main-file)
          (delete-file main-file))
        (dolist (f written-use-files)
          (when (file-exists-p f)
            (delete-file f)))))))

;;;###autoload
(defalias 'org-babel-execute:purs #'org-babel-execute:purescript)

;;;###autoload
(defun ob-purescript-visit-project ()
  "Open the cached `Main.purs' for the PureScript source block at point."
  (interactive)
  (let* ((info (org-babel-get-src-block-info 'no-eval))
         (params (nth 2 info))
         (runner (ob-purescript--resolve-runner (cdr (assq :runner params))))
         (existing-dir (ob-purescript--existing-project-dir params))
         (dir (or existing-dir
                  (let ((deps (ob-purescript--normalize-deps (cdr (assq :deps params))))
                        (pkg-set (or (cdr (assq :package-set params))
                                     (ob-purescript--detect-package-set runner))))
                    (expand-file-name
                     (ob-purescript--workspace-key deps pkg-set)
                     ob-purescript-cache-dir))))
         (main-file (ob-purescript--module-to-path
                     dir (or (cdr (assq :module params)) "Main"))))
    (if (file-exists-p main-file)
        (find-file main-file)
      (user-error "Workspace not yet generated (%s); execute the block first" dir))))

;;;###autoload
(defun ob-purescript-clear-cache ()
  "Delete all cached workspaces in `ob-purescript-cache-dir'."
  (interactive)
  (when (and (file-directory-p ob-purescript-cache-dir)
             (or (not (called-interactively-p 'interactive))
                 (yes-or-no-p
                  (format "Delete PureScript Babel cache at %s? "
                          ob-purescript-cache-dir))))
    (delete-directory ob-purescript-cache-dir t)
    (message "Cleared ob-purescript cache: %s" ob-purescript-cache-dir)))

(provide 'ob-purescript)
;;; ob-purescript.el ends here
