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
(require 'json)
(require 'ob)
(require 'ob-eval)
(require 'ob-ref)
(require 'org-element)
(require 'seq)
(require 'subr-x)
(require 'xdg nil t)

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
   (if (fboundp 'xdg-cache-home)
       (xdg-cache-home)
     (or (getenv "XDG_CACHE_HOME") "~/.cache")))
  "Directory used to cache generated Spago/Iris workspaces."
  :type 'directory
  :group 'ob-purescript)

(defcustom ob-purescript-default-deps '("console" "effect" "prelude")
  "Default Spago dependencies included in every cached workspace."
  :type '(repeat string)
  :group 'ob-purescript)

(defcustom ob-purescript-package-set nil
  "Package set for generated workspaces: a registry version or a URL.
Examples: \"85.6.0\" (emits `packageSet.registry') or an `https://...'
packages.json URL (emits `packageSet.url').  When nil, the latest
version supported by `iris new' is detected once and cached."
  :type '(choice (const :tag "Auto-detect" nil)
                 (string :tag "Registry version or packages.json URL"))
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

(defvaralias 'org-babel-default-header-args:purs
  'org-babel-default-header-args:purescript)

(defvar org-babel-default-header-args:purescript
  '((:results . "output"))
  "Default header arguments for PureScript source blocks.")

(defvaralias 'org-babel-header-args:purs
  'org-babel-header-args:purescript)

(defvar org-babel-header-args:purescript
  '((deps . :any)
    (executable . :any)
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
(with-eval-after-load 'org-src
  (add-to-list 'org-src-lang-modes '("purescript" . purescript))
  (add-to-list 'org-src-lang-modes '("purs" . purescript)))

;;;###autoload
(with-eval-after-load 'ob-tangle
  (add-to-list 'org-babel-tangle-lang-exts '("purescript" . "purs"))
  (add-to-list 'org-babel-tangle-lang-exts '("purs" . "purs")))

(cl-defstruct (ob-purescript-config (:constructor ob-purescript-config-create))
  "Immutable snapshot of `ob-purescript' user configuration."
  runner
  iris-exe
  spago-exe
  node-exe
  cache-dir
  default-deps
  package-set
  auto-wrap-main
  default-imports)

(cl-defstruct (ob-purescript-spec (:constructor ob-purescript-spec-create))
  "Parsed PureScript Babel execution specification."
  runner-choice
  executable
  workspace
  module-name
  wrap-mode
  imports
  vars
  use-blocks
  cmdline
  result-params)

(defun ob-purescript--normalize-executable (exe)
  "Normalize executable EXE, expanding `~' and relative paths with slashes.
Bare command names are returned unchanged so `PATH' lookup still applies."
  (when (and exe (not (string-empty-p (string-trim (format "%s" exe)))))
    (let ((s (string-trim (format "%s" exe))))
      (if (or (string-prefix-p "~" s)
              (string-match-p "/" s))
          (expand-file-name s)
        s))))

(defun ob-purescript--current-config ()
  "Capture current `defcustom' values into an `ob-purescript-config'."
  (ob-purescript-config-create
   :runner ob-purescript-runner
   :iris-exe (or (ob-purescript--normalize-executable ob-purescript-iris-executable)
                 "iris")
   :spago-exe (or (ob-purescript--normalize-executable ob-purescript-spago-executable)
                  "spago")
   :node-exe (or (ob-purescript--normalize-executable ob-purescript-node-executable)
                 "node")
   :cache-dir ob-purescript-cache-dir
   :default-deps ob-purescript-default-deps
   :package-set ob-purescript-package-set
   :auto-wrap-main ob-purescript-auto-wrap-main
   :default-imports ob-purescript-default-imports))

(defun ob-purescript--parse-runner-choice (param-runner default-runner)
  "Normalize PARAM-RUNNER (falling back to DEFAULT-RUNNER) into a closed symbol.
Returns one of `auto', `iris', or `spago'."
  (let ((sym (cond
              ((null param-runner) default-runner)
              ((symbolp param-runner) param-runner)
              ((stringp param-runner) (intern param-runner))
              (t default-runner))))
    (if (memq sym '(auto iris spago))
        sym
      'auto)))

(defun ob-purescript--resolve-runner (choice config &optional spec-executable)
  "Resolve runner CHOICE (`auto', `iris', `spago') using CONFIG.
When SPEC-EXECUTABLE is provided, prefer it for `auto' detection.
Returns `iris' or `spago'."
  (pcase-exhaustive choice
    ('iris 'iris)
    ('spago 'spago)
    ('auto (if (executable-find
                (or spec-executable (ob-purescript-config-iris-exe config)))
               'iris
             'spago))))

(defun ob-purescript--resolve-executable (runner spec-executable config)
  "Return the executable path for RUNNER, preferring SPEC-EXECUTABLE over CONFIG."
  (or spec-executable
      (pcase-exhaustive runner
        ('iris (ob-purescript-config-iris-exe config))
        ('spago (ob-purescript-config-spago-exe config)))))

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

(defun ob-purescript--normalize-deps (deps-arg &optional default-deps)
  "Return a sorted, deduplicated list of Spago dependency names for DEPS-ARG.
DEFAULT-DEPS defaults to `ob-purescript-default-deps' when omitted."
  (let* ((defaults (or default-deps ob-purescript-default-deps))
         (combined (seq-uniq (append defaults
                                     (ob-purescript--parse-list-arg deps-arg)))))
    (sort (copy-sequence combined) #'string<)))

(defun ob-purescript--extract-registry-version (yaml-text)
  "Extract the registry package set version string from YAML-TEXT, or nil."
  (save-match-data
    (when (string-match "registry:[ \t]*\\([0-9]+\\.[0-9]+\\.[0-9]+\\)" yaml-text)
      (match-string 1 yaml-text))))

(defun ob-purescript--detect-package-set (runner config)
  "Detect a PureScript registry package set version using RUNNER and CONFIG.
Returns `(ok . VERSION)' or `(err . MESSAGE)'."
  (let* ((tmp-root (make-temp-file "ob-ps-detect-" t))
         (probe-dir (expand-file-name "ob-ps-probe" tmp-root)))
    (unwind-protect
        (progn
          (make-directory probe-dir t)
          (let* ((default-directory probe-dir)
                 (res (pcase-exhaustive runner
                        ('iris (ob-purescript--run-process
                                (ob-purescript-config-iris-exe config) '("new")))
                        ('spago (ob-purescript--run-process
                                 (ob-purescript-config-spago-exe config) '("init")))))
                 (yaml-file (expand-file-name "spago.yaml" probe-dir)))
            (cond
             ((not (zerop (plist-get res :exit)))
              (cons 'err (format "ob-purescript: failed to detect package set with %s: %s"
                                 runner
                                 (string-trim (concat (plist-get res :stdout)
                                                      (plist-get res :stderr))))))
             ((not (file-exists-p yaml-file))
              (cons 'err (format "ob-purescript: %s did not generate spago.yaml" runner)))
             (t
              (let ((ver (ob-purescript--extract-registry-version
                          (with-temp-buffer
                            (insert-file-contents yaml-file)
                            (buffer-string)))))
                (if ver
                    (cons 'ok ver)
                  (cons 'err "ob-purescript: could not parse registry version from spago.yaml")))))))
      (delete-directory tmp-root t))))

(defun ob-purescript--resolve-package-set (explicit-pkg-set runner config)
  "Resolve package set version from EXPLICIT-PKG-SET, cache, or RUNNER.
Returns `(ok . VERSION)' or `(err . MESSAGE)'."
  (cond
   (explicit-pkg-set (cons 'ok explicit-pkg-set))
   ((ob-purescript-config-package-set config)
    (cons 'ok (ob-purescript-config-package-set config)))
   (ob-purescript--detected-package-set
    (cons 'ok ob-purescript--detected-package-set))
   (t
    (let ((detected (ob-purescript--detect-package-set runner config)))
      (when (eq (car detected) 'ok)
        (setq ob-purescript--detected-package-set (cdr detected)))
      detected))))

(defun ob-purescript--parse-package-set (value)
  "Classify package-set VALUE as `(url . URL)' or `(registry . VERSION)'."
  (let ((trimmed (string-trim (format "%s" value))))
    (if (string-match-p "\\`https?://" trimmed)
        (cons 'url trimmed)
      (cons 'registry trimmed))))

(defun ob-purescript--generate-spago-yaml (pkg-name deps package-set)
  "Generate `spago.yaml' contents for PKG-NAME, DEPS, and PACKAGE-SET."
  (let ((pkg-set-line
         (pcase-exhaustive (ob-purescript--parse-package-set package-set)
           (`(url . ,url) (format "    url: %s\n" url))
           (`(registry . ,ver) (format "    registry: %s\n" ver)))))
    (concat
     "package:\n"
     (format "  name: %s\n" pkg-name)
     "  dependencies:\n"
     (mapconcat (lambda (d) (format "    - %s" d)) deps "\n")
     "\n"
     "workspace:\n"
     "  packageSet:\n"
     pkg-set-line)))

(defun ob-purescript--workspace-key (deps package-set &optional executable)
  "Compute a Spago package / cache directory name for DEPS and PACKAGE-SET.
When EXECUTABLE is non-nil, include it in the hash to isolate backend outputs."
  (let* ((payload (if executable
                      (format "%s:%s:%s" package-set (string-join deps ",") executable)
                    (format "%s:%s" package-set (string-join deps ","))))
         (hash (substring (secure-hash 'sha256 payload) 0 12)))
    (format "ob-ps-%s" hash)))

(defun ob-purescript--ensure-workspace (deps package-set cache-dir &optional executable)
  "Ensure a cached Spago workspace exists in CACHE-DIR for DEPS and PACKAGE-SET.
Optional EXECUTABLE isolates workspaces for custom backend executables.
Returns the workspace directory path."
  (let* ((pkg-name (ob-purescript--workspace-key deps package-set executable))
         (dir (expand-file-name pkg-name cache-dir))
         (yaml-file (expand-file-name "spago.yaml" dir))
         (src-dir (expand-file-name "src" dir))
         (expected (ob-purescript--generate-spago-yaml pkg-name deps package-set))
         (current (when (file-exists-p yaml-file)
                    (with-temp-buffer
                      (insert-file-contents yaml-file)
                      (buffer-string)))))
    (make-directory src-dir t)
    (unless (equal current expected)
      (with-temp-file yaml-file
        (insert expected)))
    dir))

(defun ob-purescript--clean-src-dir (dir)
  "Remove `.purs' files under DIR/src so stale modules do not break compilation."
  (let ((src-dir (expand-file-name "src" dir)))
    (when (file-directory-p src-dir)
      (seq-do #'delete-file (directory-files-recursively src-dir "\\.purs\\'")))))

(defun ob-purescript--escape-string (str)
  "Escape STR as a PureScript string literal."
  (let ((escaped (seq-reduce
                  (lambda (acc pair)
                    (replace-regexp-in-string (regexp-quote (car pair))
                                              (cdr pair) acc t t))
                  '(("\\" . "\\\\")
                    ("\"" . "\\\"")
                    ("\n" . "\\n")
                    ("\r" . "\\r")
                    ("\t" . "\\t"))
                  str)))
    (concat "\"" escaped "\"")))

(defun ob-purescript--infer-element-type (items)
  "Infer homogeneous PureScript element type symbol for list ITEMS.
Returns one of `int', `number', or `string'."
  (cond
   ((null items) 'string)
   ((cl-every #'integerp items) 'int)
   ((cl-every #'numberp items) 'number)
   (t 'string)))

(defun ob-purescript--element-type-name (elem-type)
  "Return the PureScript type name string for ELEM-TYPE symbol."
  (pcase-exhaustive elem-type
    ('int "Int")
    ('number "Number")
    ('string "String")))

(defun ob-purescript--format-scalar (val elem-type)
  "Format scalar VAL as a PureScript expression of ELEM-TYPE symbol."
  (pcase-exhaustive elem-type
    ('int (number-to-string val))
    ('number (if (integerp val)
                 (format "%d.0" val)
               (number-to-string val)))
    ('string (ob-purescript--escape-string (format "%s" val)))))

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
          ;; 2D table (strip Org `hline' separators)
          (let* ((clean-rows (cl-remove 'hline val))
                 (flat (apply #'append clean-rows))
                 (elem-type (ob-purescript--infer-element-type flat))
                 (type-name (ob-purescript--element-type-name elem-type))
                 (rows (mapconcat
                        (lambda (row)
                          (concat "["
                                  (mapconcat
                                   (lambda (cell)
                                     (ob-purescript--format-scalar cell elem-type))
                                   row ", ")
                                  "]"))
                        clean-rows ", ")))
            (format "%s :: Array (Array %s)\n%s = [%s]" ident type-name ident rows))
        ;; 1D list
        (let* ((elem-type (ob-purescript--infer-element-type val))
               (type-name (ob-purescript--element-type-name elem-type))
               (elems (mapconcat
                       (lambda (item)
                         (ob-purescript--format-scalar item elem-type))
                       val ", ")))
          (format "%s :: Array %s\n%s = [%s]" ident type-name ident elems))))
     (t
      (format "%s :: String\n%s = %s"
              ident ident (ob-purescript--escape-string (format "%s" val)))))))

(defun ob-purescript--format-vars-alist (vars)
  "Format VARS alist as top-level PureScript bindings, or nil if empty."
  (when vars
    (mapconcat (lambda (pair)
                 (ob-purescript--var-to-purescript
                  (symbol-name (car pair))
                  (cdr pair)))
               vars
               "\n\n")))

(defun ob-purescript--split-leading-imports (body)
  "Split BODY into (IMPORTS . REST) where IMPORTS are leading import lines."
  (let* ((lines (split-string body "\n"))
         (header-line-p (lambda (line)
                          (or (string-match-p "^[ \t]*import[ \t]+" line)
                              (string-match-p "^[ \t]*$" line))))
         (header-lines (seq-take-while header-line-p lines))
         (rest-lines (seq-drop-while header-line-p lines))
         (normalized-header (mapcar (lambda (l)
                                      (if (string-match-p "^[ \t]*$" l)
                                          ""
                                        (string-trim l)))
                                    header-lines)))
    (cons (string-trim (string-join normalized-header "\n"))
          (string-trim (string-join rest-lines "\n")))))

(defun ob-purescript--indent-lines (text spaces)
  "Indent every non-empty line in TEXT by SPACES spaces."
  (let ((pad (make-string spaces ?\s)))
    (mapconcat (lambda (line)
                 (if (string-empty-p (string-trim-right line))
                     ""
                   (concat pad line)))
               (split-string text "\n")
               "\n")))

(defun ob-purescript--extract-module-name (source)
  "Return the declared PureScript module name in SOURCE, or nil."
  (save-match-data
    (when (string-match "^[ \t]*module[ \t]+\\([A-Z][A-Za-z0-9_.]*\\)" source)
      (match-string 1 source))))

(defun ob-purescript--parse-wrap-mode (body main-arg result-params auto-wrap-main)
  "Determine the closed wrap-mode symbol for BODY and header arguments.
Returns one of `raw', `module-only', `main-output', or `main-value'."
  (let ((wrap-main (cond
                    ((equal main-arg "no") nil)
                    ((equal main-arg "yes") t)
                    (t auto-wrap-main)))
        (value-mode (and (member "value" result-params)
                         (not (member "output" result-params))))
        (has-module (string-match-p "^[ \t]*module[ \t]+" body))
        (has-main (string-match-p "^[ \t]*main[ \t]*\\(::\\|=\\)" body)))
    (cond
     ((and has-module (or has-main (not wrap-main))) 'raw)
     ((or has-main (not wrap-main)) 'module-only)
     (value-mode 'main-value)
     (t 'main-output))))

(defun ob-purescript--parse-spec (body params config existing-dir)
  "Parse BODY, Org Babel PARAMS, CONFIG, and EXISTING-DIR into a spec struct."
  (let* ((result-params (cdr (assq :result-params params)))
         (executable (ob-purescript--normalize-executable
                      (cdr (assq :executable params))))
         (module-name (or (cdr (assq :module params))
                          (ob-purescript--extract-module-name body)
                          (if existing-dir "OrgBabelMain" "Main")))
         (workspace (if existing-dir
                        (cons 'existing existing-dir)
                      (cons 'cached
                            (list :deps (ob-purescript--normalize-deps
                                         (cdr (assq :deps params))
                                         (ob-purescript-config-default-deps config))
                                  :package-set (cdr (assq :package-set params))
                                  :executable executable)))))
    (ob-purescript-spec-create
     :runner-choice (ob-purescript--parse-runner-choice
                     (cdr (assq :runner params))
                     (ob-purescript-config-runner config))
     :executable executable
     :workspace workspace
     :module-name module-name
     :wrap-mode (ob-purescript--parse-wrap-mode
                 body
                 (cdr (assq :main params))
                 result-params
                 (ob-purescript-config-auto-wrap-main config))
     :imports (ob-purescript--parse-imports-arg (cdr (assq :imports params)))
     :vars (org-babel--get-vars params)
     :use-blocks (ob-purescript--parse-list-arg (cdr (assq :use params)))
     :cmdline (cdr (assq :cmdline params))
     :result-params result-params)))

(defun ob-purescript--merge-imports (default-imports extra-imports user-imports)
  "Combine DEFAULT-IMPORTS, EXTRA-IMPORTS, and USER-IMPORTS without duplicates."
  (let ((filtered-defaults
         (seq-remove
          (lambda (imp)
            (let ((mod (car (split-string imp "[ \t(]+"))))
              (string-match-p (concat "^import[ \t]+" (regexp-quote mod) "\\b")
                              user-imports)))
          default-imports)))
    (string-join
     (append (mapcar (lambda (i) (concat "import " i)) filtered-defaults)
             (mapcar (lambda (i) (concat "import " i)) extra-imports)
             (unless (string-empty-p user-imports)
               (list user-imports)))
     "\n")))

(defun ob-purescript--render-source (body spec default-imports)
  "Render full PureScript source for BODY using SPEC and DEFAULT-IMPORTS."
  (let ((module-name (ob-purescript-spec-module-name spec))
        (var-defs (ob-purescript--format-vars-alist (ob-purescript-spec-vars spec)))
        (extra-imports (ob-purescript-spec-imports spec)))
    (pcase-exhaustive (ob-purescript-spec-wrap-mode spec)
      ('raw
       (concat body
               (when var-defs (concat "\n\n" var-defs))
               "\n"))
      ('module-only
       (let* ((split (ob-purescript--split-leading-imports body))
              (imports-block (ob-purescript--merge-imports
                              default-imports extra-imports (car split))))
         (concat (format "module %s where\n\n" module-name)
                 imports-block
                 "\n\n"
                 (cdr split)
                 (when var-defs (concat "\n\n" var-defs))
                 "\n")))
      ('main-output
       (let* ((split (ob-purescript--split-leading-imports body))
              (imports-block (ob-purescript--merge-imports
                              default-imports extra-imports (car split))))
         (concat (format "module %s where\n\n" module-name)
                 imports-block
                 "\n\n"
                 (when var-defs (concat var-defs "\n\n"))
                 (format "main :: Effect Unit\nmain = do\n%s\n"
                         (ob-purescript--indent-lines (cdr split) 2)))))
      ('main-value
       (let* ((split (ob-purescript--split-leading-imports body))
              (imports-block (ob-purescript--merge-imports
                              default-imports extra-imports (car split))))
         (concat (format "module %s where\n\n" module-name)
                 imports-block
                 "\n\n"
                 (when var-defs (concat var-defs "\n\n"))
                 (format "main :: Effect Unit\nmain = logShow (\n%s\n)\n"
                         (ob-purescript--indent-lines (cdr split) 2))))))))

(defun ob-purescript--prepare-source (body params module-name)
  "Prepare full PureScript source for MODULE-NAME from BODY and PARAMS."
  (let* ((cfg (ob-purescript--current-config))
         (spec (ob-purescript--parse-spec
                body (cons (cons :module module-name) params) cfg nil)))
    (ob-purescript--render-source
     body spec (ob-purescript-config-default-imports cfg))))

(defun ob-purescript--block-contents (block-name)
  "Look up named Org source block BLOCK-NAME.
Returns `(ok . CONTENTS)' or `(err . MESSAGE)'."
  (cond
   ((org-babel-find-named-block block-name)
    (cons 'ok
          (save-excursion
            (org-babel-goto-named-src-block block-name)
            (org-element-property :value (org-element-at-point)))))
   ((nth 2 (assoc-string block-name org-babel-library-of-babel))
    (cons 'ok (nth 2 (assoc-string block-name org-babel-library-of-babel))))
   (t
    (cons 'err (format "ob-purescript: referenced `:use' block `%s' not found"
                       block-name)))))

(defun ob-purescript--module-to-path (root module-name)
  "Return the `.purs' file path under ROOT/src for MODULE-NAME."
  (let ((rel (concat (replace-regexp-in-string "\\." "/" module-name) ".purs")))
    (expand-file-name rel (expand-file-name "src" root))))

(defun ob-purescript--block-name-to-module (block-name)
  "Convert Org BLOCK-NAME to a valid PascalCase PureScript module name."
  (mapconcat
   (lambda (segment)
     (mapconcat
      (lambda (part)
        (if (string-empty-p part)
            ""
          (concat (upcase (substring part 0 1)) (substring part 1))))
      (split-string segment "[-_ \t]+" t)
      ""))
   (split-string block-name "\\." t)
   "."))

(defun ob-purescript--prepare-use-module (block-name contents)
  "Build `(MODULE-NAME . SOURCE)' for a `:use' block named BLOCK-NAME."
  (let* ((declared (ob-purescript--extract-module-name contents))
         (mod-name (or declared (ob-purescript--block-name-to-module block-name)))
         (final-src (if declared
                        contents
                      (format "module %s where\n\n%s\n" mod-name contents))))
    (cons mod-name final-src)))

(defun ob-purescript--write-use-modules (dir block-names)
  "Write Org blocks listed in BLOCK-NAMES as PureScript modules under DIR/src.
Returns `(ok . PATHS)' or `(err . MESSAGE)'."
  (let* ((looked-up (seq-map (lambda (name)
                               (cons name (ob-purescript--block-contents name)))
                             block-names))
         (first-err (seq-find (lambda (entry) (eq (cadr entry) 'err)) looked-up)))
    (if first-err
        (cdr first-err)
      (cons 'ok
            (seq-map
             (lambda (entry)
               (let* ((prepared (ob-purescript--prepare-use-module
                                 (car entry) (cddr entry)))
                      (path (ob-purescript--module-to-path dir (car prepared))))
                 (make-directory (file-name-directory path) t)
                 (with-temp-file path
                   (insert (cdr prepared)))
                 path))
             looked-up)))))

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

(defun ob-purescript--spago-node-expr (module-name)
  "Return the Node.js ESM expression to invoke `main' in MODULE-NAME."
  (let ((entry (format "./output/%s/index.js" module-name)))
    (format "import { main } from %s; main();" (json-encode-string entry))))

(defun ob-purescript--execute-in-dir (dir module-name runner cmdline config
                                          &optional spec-executable)
  "Build and run MODULE-NAME in DIR using RUNNER, CMDLINE, and CONFIG.
Optional SPEC-EXECUTABLE overrides the runner executable from CONFIG.
Returns `(ok . STDOUT)' or `(err . (:exit INT :output STRING))'."
  (let ((default-directory dir)
        (exe (ob-purescript--resolve-executable runner spec-executable config))
        (extra-args (when cmdline (split-string-and-unquote cmdline))))
    (pcase-exhaustive runner
      ('iris
       (let* ((args (append (list "run" "--quiet" "--color" "never"
                                  "--main" module-name)
                            (when extra-args (cons "--" extra-args))))
              (res (ob-purescript--run-process exe args)))
         (if (zerop (plist-get res :exit))
             (cons 'ok (plist-get res :stdout))
           (cons 'err (list :exit (plist-get res :exit)
                            :output (concat (plist-get res :stdout)
                                            (plist-get res :stderr)))))))
      ('spago
       (let ((build-res (ob-purescript--run-process exe '("build"))))
         (if (not (zerop (plist-get build-res :exit)))
             (cons 'err (list :exit (plist-get build-res :exit)
                              :output (concat (plist-get build-res :stdout)
                                              (plist-get build-res :stderr))))
           (let* ((js (ob-purescript--spago-node-expr module-name))
                  (node-args (append (list "--input-type=module" "-e" js)
                                     (when extra-args (cons "--" extra-args))))
                  (run-res (ob-purescript--run-process
                            (ob-purescript-config-node-exe config) node-args)))
             (if (zerop (plist-get run-res :exit))
                 (cons 'ok (plist-get run-res :stdout))
               (cons 'err (list :exit (plist-get run-res :exit)
                                :output (concat (plist-get run-res :stdout)
                                                (plist-get run-res :stderr))))))))))))

(defun ob-purescript--existing-project-dir (params)
  "Return dominating project root for `:dir' in PARAMS if `spago.yaml' exists."
  (when-let* ((dir (cdr (assq :dir params)))
              (expanded (expand-file-name dir))
              (root (locate-dominating-file expanded "spago.yaml")))
    (expand-file-name root)))

(defun ob-purescript--resolve-workspace-dir (workspace runner config ensure-p)
  "Resolve WORKSPACE sum type to `(ok . DIR)' or `(err . MESSAGE)'.
When ENSURE-P is non-nil, create cached workspace directory and `spago.yaml'."
  (pcase-exhaustive workspace
    (`(existing . ,dir) (cons 'ok dir))
    (`(cached . ,plist)
     (let* ((deps (plist-get plist :deps))
            (executable (plist-get plist :executable))
            (pkg-res (ob-purescript--resolve-package-set
                      (plist-get plist :package-set) runner config)))
       (if (eq (car pkg-res) 'err)
           pkg-res
         (let ((pkg-set (cdr pkg-res))
               (cache-dir (ob-purescript-config-cache-dir config)))
           (cons 'ok
                 (if ensure-p
                     (ob-purescript--ensure-workspace
                      deps pkg-set cache-dir executable)
                   (expand-file-name
                    (ob-purescript--workspace-key deps pkg-set executable)
                    cache-dir)))))))))

;;;###autoload
(defun org-babel-expand-body:purescript (body params)
  "Expand PureScript BODY according to PARAMS."
  (let* ((cfg (ob-purescript--current-config))
         (existing-dir (ob-purescript--existing-project-dir params))
         (spec (ob-purescript--parse-spec body params cfg existing-dir)))
    (ob-purescript--render-source
     body spec (ob-purescript-config-default-imports cfg))))

;;;###autoload
(defalias 'org-babel-expand-body:purs #'org-babel-expand-body:purescript)

;;;###autoload
(defun org-babel-prep-session:purescript (_session _params)
  "Signal an error because PureScript Babel sessions are not supported."
  (error "PureScript sessions are not supported"))

;;;###autoload
(defalias 'org-babel-prep-session:purs #'org-babel-prep-session:purescript)

;;;###autoload
(defun org-babel-execute:purescript (body params)
  "Execute a block of PureScript BODY with Org Babel PARAMS."
  (let* ((cfg (ob-purescript--current-config))
         (existing-dir (ob-purescript--existing-project-dir params))
         (spec (ob-purescript--parse-spec body params cfg existing-dir))
         (runner (ob-purescript--resolve-runner
                  (ob-purescript-spec-runner-choice spec)
                  cfg
                  (ob-purescript-spec-executable spec)))
         (dir-res (ob-purescript--resolve-workspace-dir
                   (ob-purescript-spec-workspace spec) runner cfg t)))
    (when (eq (car dir-res) 'err)
      (error "%s" (cdr dir-res)))
    (let* ((dir (cdr dir-res))
           (module-name (ob-purescript-spec-module-name spec))
           (source (ob-purescript--render-source
                    body spec (ob-purescript-config-default-imports cfg)))
           (main-file (ob-purescript--module-to-path dir module-name))
           (cleanup-p (eq (car (ob-purescript-spec-workspace spec)) 'existing)))
      (unless cleanup-p
        (ob-purescript--clean-src-dir dir))
      (let ((use-res (ob-purescript--write-use-modules
                      dir (ob-purescript-spec-use-blocks spec))))
        (when (eq (car use-res) 'err)
          (error "%s" (cdr use-res)))
        (let ((written-use-files (cdr use-res)))
          (unwind-protect
              (progn
                (make-directory (file-name-directory main-file) t)
                (with-temp-file main-file
                  (insert source))
                (pcase-exhaustive
                    (ob-purescript--execute-in-dir
                     dir module-name runner
                     (ob-purescript-spec-cmdline spec)
                     cfg
                     (ob-purescript-spec-executable spec))
                  (`(ok . ,output)
                   (org-babel-result-cond (ob-purescript-spec-result-params spec)
                     output
                     (org-babel-read (string-trim-right output) t)))
                  (`(err . ,info)
                   (org-babel-eval-error-notify
                    (plist-get info :exit)
                    (plist-get info :output))
                   nil)))
            ;; When running inside a user's existing project, remove temporary files.
            (when cleanup-p
              (when (file-exists-p main-file)
                (delete-file main-file))
              (seq-do (lambda (f)
                        (when (file-exists-p f)
                          (delete-file f)))
                      written-use-files))))))))

;;;###autoload
(defalias 'org-babel-execute:purs #'org-babel-execute:purescript)

;;;###autoload
(defun ob-purescript-visit-project ()
  "Open the cached `Main.purs' for the PureScript source block at point."
  (interactive)
  (let ((info (org-babel-get-src-block-info 'no-eval)))
    (unless info
      (user-error "Point is not inside an Org source block"))
    (unless (member (nth 0 info) '("purescript" "purs"))
      (user-error "Source block at point is `%s', not purescript" (nth 0 info)))
    (let* ((cfg (ob-purescript--current-config))
           (body (nth 1 info))
           (params (nth 2 info))
           (existing-dir (ob-purescript--existing-project-dir params))
           (spec (ob-purescript--parse-spec body params cfg existing-dir))
           (runner (ob-purescript--resolve-runner
                    (ob-purescript-spec-runner-choice spec)
                    cfg
                    (ob-purescript-spec-executable spec)))
           (dir-res (ob-purescript--resolve-workspace-dir
                     (ob-purescript-spec-workspace spec) runner cfg nil)))
      (when (eq (car dir-res) 'err)
        (user-error "%s" (cdr dir-res)))
      (let* ((dir (cdr dir-res))
             (main-file (ob-purescript--module-to-path
                         dir (ob-purescript-spec-module-name spec))))
        (if (file-exists-p main-file)
            (find-file main-file)
          (user-error "Workspace not yet generated (%s); execute the block first" dir))))))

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
