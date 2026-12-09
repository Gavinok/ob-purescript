;;; ob-purescript-test.el --- Tests for ob-purescript -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'org)
(require 'ob-purescript)

(ert-deftest ob-purescript-test-parse-list-arg ()
  (should (equal (ob-purescript--parse-list-arg nil) nil))
  (should (equal (ob-purescript--parse-list-arg "arrays maybe, strings")
                 '("arrays" "maybe" "strings")))
  (should (equal (ob-purescript--parse-list-arg 'arrays) '("arrays")))
  (should (equal (ob-purescript--parse-list-arg '(arrays "maybe"))
                 '("arrays" "maybe"))))

(ert-deftest ob-purescript-test-normalize-deps ()
  (let ((ob-purescript-default-deps '("prelude" "effect" "console")))
    (should (equal (ob-purescript--normalize-deps "arrays prelude maybe")
                   '("arrays" "console" "effect" "maybe" "prelude")))
    (should (equal (ob-purescript--normalize-deps '(maybe arrays))
                   '("arrays" "console" "effect" "maybe" "prelude")))))

(ert-deftest ob-purescript-test-workspace-key-valid-spago-name ()
  (let ((k1 (ob-purescript--workspace-key '("console" "effect" "prelude") "85.6.0"))
        (k2 (ob-purescript--workspace-key '("console" "effect" "prelude") "85.6.0"))
        (k3 (ob-purescript--workspace-key '("arrays" "console" "effect" "prelude") "85.6.0")))
    (should (equal k1 k2))
    (should-not (equal k1 k3))
    (should (string-match-p "\\`[a-z0-9-]+\\'" k1))))

(ert-deftest ob-purescript-test-generate-spago-yaml ()
  (let ((yaml (ob-purescript--generate-spago-yaml
               "ob-ps-abc123" '("arrays" "console" "effect" "prelude") "85.6.0")))
    (should (string-match-p "name: ob-ps-abc123" yaml))
    (should (string-match-p "- arrays" yaml))
    (should (string-match-p "registry: 85\\.6\\.0" yaml))))

(ert-deftest ob-purescript-test-package-set-url ()
  (let* ((url "https://raw.githubusercontent.com/rowtype-yoga/purescript-go-package-sets/go-0.1.18-20261201/packages.json")
         (yaml (ob-purescript--generate-spago-yaml
                "ob-ps-go123" '("effect" "go-io" "prelude") url)))
    (should (equal (ob-purescript--parse-package-set url) (cons 'url url)))
    (should (equal (ob-purescript--parse-package-set "85.6.0") (cons 'registry "85.6.0")))
    (should (string-match-p (concat "url: " (regexp-quote url)) yaml))
    (should-not (string-match-p "registry:" yaml))
    (should (string-match-p "\\`ob-ps-[0-9a-f]+\\'"
                            (ob-purescript--workspace-key '("effect" "go-io" "prelude") url))))
  ;; Existing stale spago.yaml should be refreshed when generated content differs.
  (let* ((cache (make-temp-file "ob-ps-cache-" t))
         (url "https://example.com/packages.json")
         (deps '("console" "effect" "prelude"))
         (dir (ob-purescript--ensure-workspace deps url cache))
         (yaml-file (expand-file-name "spago.yaml" dir)))
    (unwind-protect
        (progn
          (with-temp-file yaml-file (insert "stale: true\n"))
          (ob-purescript--ensure-workspace deps url cache)
          (with-temp-buffer
            (insert-file-contents yaml-file)
            (should (string-match-p "url: https://example\\.com/packages\\.json" (buffer-string)))))
      (delete-directory cache t))))

(ert-deftest ob-purescript-test-var-to-purescript ()
  (should (equal (ob-purescript--var-to-purescript "x" 42)
                 "x :: Int\nx = 42"))
  (should (equal (ob-purescript--var-to-purescript "Pi" 3.14)
                 "pi :: Number\npi = 3.14"))
  (should (equal (ob-purescript--var-to-purescript "msg" "hi \"there\"\n")
                 "msg :: String\nmsg = \"hi \\\"there\\\"\\n\""))
  (should (equal (ob-purescript--var-to-purescript "nums" '(1 2 3))
                 "nums :: Array Int\nnums = [1, 2, 3]"))
  (should (equal (ob-purescript--var-to-purescript "tbl" '(("a" "b") ("c" "d")))
                 "tbl :: Array (Array String)\ntbl = [[\"a\", \"b\"], [\"c\", \"d\"]]")))

(ert-deftest ob-purescript-test-var-table-strips-hline ()
  (should (equal (ob-purescript--var-to-purescript
                  "tbl" '(("a" "b") hline ("c" "d")))
                 "tbl :: Array (Array String)\ntbl = [[\"a\", \"b\"], [\"c\", \"d\"]]"))
  (should (equal (ob-purescript--var-to-purescript
                  "nums" '((1 2) hline (3 4)))
                 "nums :: Array (Array Int)\nnums = [[1, 2], [3, 4]]")))

(ert-deftest ob-purescript-test-purs-header-aliases ()
  (should (boundp 'org-babel-default-header-args:purs))
  (should (equal org-babel-default-header-args:purs
                 org-babel-default-header-args:purescript))
  (should (boundp 'org-babel-header-args:purs))
  (should (equal org-babel-header-args:purs
                 org-babel-header-args:purescript)))

(ert-deftest ob-purescript-test-expand-body-and-prep-session ()
  (should (fboundp 'org-babel-expand-body:purescript))
  (should (fboundp 'org-babel-expand-body:purs))
  (let ((expanded (org-babel-expand-body:purescript
                   "logShow x"
                   '((:result-params "output")
                     (:var . (x . 7))))))
    (should (string-match-p "x :: Int\nx = 7" expanded))
    (should (string-match-p "main :: Effect Unit" expanded)))
  (should (fboundp 'org-babel-prep-session:purescript))
  (should (fboundp 'org-babel-prep-session:purs))
  (should-error (org-babel-prep-session:purescript "s" nil)))

(ert-deftest ob-purescript-test-declared-module-name ()
  (should (fboundp 'ob-purescript--extract-module-name))
  (should (equal (ob-purescript--extract-module-name
                  "module Foo.Bar where\nimport Prelude\nmain = pure unit")
                 "Foo.Bar"))
  (should-not (ob-purescript--extract-module-name "log \"hi\"")))

(ert-deftest ob-purescript-test-use-module-name-sanitization ()
  (should (fboundp 'ob-purescript--block-name-to-module))
  (should (equal (ob-purescript--block-name-to-module "my-helper") "MyHelper"))
  (should (equal (ob-purescript--block-name-to-module "math_utils") "MathUtils"))
  (should (equal (ob-purescript--block-name-to-module "MathHelper") "MathHelper"))
  (should (equal (ob-purescript--block-name-to-module "foo.bar-baz") "Foo.BarBaz")))

(ert-deftest ob-purescript-test-existing-project-dir-dominating ()
  (let* ((root (make-temp-file "ob-ps-proj-" t))
         (sub (expand-file-name "src/nested" root)))
    (unwind-protect
        (progn
          (make-directory sub t)
          (with-temp-file (expand-file-name "spago.yaml" root)
            (insert "package:\n  name: demo\n"))
          (should (equal (file-name-as-directory
                          (ob-purescript--existing-project-dir `((:dir . ,sub))))
                         (file-name-as-directory root))))
      (delete-directory root t))))

(ert-deftest ob-purescript-test-visit-project-outside-block-errors ()
  (with-temp-buffer
    (org-mode)
    (insert "Just plain text, no source block here.\n")
    (goto-char (point-min))
    (should-error (ob-purescript-visit-project) :type 'user-error)))

(ert-deftest ob-purescript-test-autoload-forms-safe ()
  (with-temp-buffer
    (insert-file-contents (locate-library "ob-purescript.el"))
    ;; Top-level autoloaded add-to-list on org-src/ob-tangle variables without
    ;; with-eval-after-load breaks autoload loading before Org loads.
    (should-not (re-search-forward
                 "^;;;###autoload\n(add-to-list 'org-\\(src-lang-modes\\|babel-tangle-lang-exts\\)"
                 nil t))))

(ert-deftest ob-purescript-test-spago-node-js-escaping ()
  (should (fboundp 'ob-purescript--spago-node-expr))
  (let ((expr (ob-purescript--spago-node-expr "Main")))
    (should (equal expr "import { main } from \"./output/Main/index.js\"; main();"))))

(ert-deftest ob-purescript-test-fp-parse-spec-and-wrap-modes ()
  (let ((cfg (ob-purescript--current-config)))
    ;; Auto-wrap output mode
    (let ((spec (ob-purescript--parse-spec
                 "log \"hi\"" '((:result-params "output")) cfg nil)))
      (should (ob-purescript-spec-p spec))
      (should (eq (ob-purescript-spec-wrap-mode spec) 'main-output))
      (should (equal (ob-purescript-spec-module-name spec) "Main"))
      (should (eq (car (ob-purescript-spec-workspace spec)) 'cached)))
    ;; Auto-wrap value mode
    (let ((spec (ob-purescript--parse-spec
                 "1 + 2" '((:result-params "value")) cfg nil)))
      (should (eq (ob-purescript-spec-wrap-mode spec) 'main-value)))
    ;; User defines main without module -> module-only
    (let ((spec (ob-purescript--parse-spec
                 "main = pure unit" '((:result-params "output")) cfg nil)))
      (should (eq (ob-purescript-spec-wrap-mode spec) 'module-only)))
    ;; Full module -> raw, module name extracted
    (let ((spec (ob-purescript--parse-spec
                 "module Custom.Mod where\nmain = pure unit"
                 '((:result-params "output")) cfg nil)))
      (should (eq (ob-purescript-spec-wrap-mode spec) 'raw))
      (should (equal (ob-purescript-spec-module-name spec) "Custom.Mod")))
    ;; Existing project workspace sum type
    (let ((spec (ob-purescript--parse-spec
                 "log \"hi\"" '((:result-params "output")) cfg "/tmp/proj")))
      (should (equal (ob-purescript-spec-workspace spec) '(existing . "/tmp/proj")))
      (should (equal (ob-purescript-spec-module-name spec) "OrgBabelMain")))))

(ert-deftest ob-purescript-test-fp-element-type-symbols ()
  (should (eq (ob-purescript--infer-element-type '(1 2 3)) 'int))
  (should (eq (ob-purescript--infer-element-type '(1 2.5)) 'number))
  (should (eq (ob-purescript--infer-element-type '("a" "b")) 'string))
  (should (eq (ob-purescript--infer-element-type nil) 'string)))

(ert-deftest ob-purescript-test-fp-split-leading-imports-pure ()
  (let ((res (ob-purescript--split-leading-imports
              "import Data.Array as Array\n\nimport Data.Maybe\n\nlet x = 1\nlogShow x")))
    (should (equal (car res) "import Data.Array as Array\n\nimport Data.Maybe"))
    (should (equal (cdr res) "let x = 1\nlogShow x")))
  (let ((res (ob-purescript--split-leading-imports "log \"no imports\"")))
    (should (equal (car res) ""))
    (should (equal (cdr res) "log \"no imports\""))))

(ert-deftest ob-purescript-test-fp-prepare-use-module-pure ()
  (should (equal (ob-purescript--prepare-use-module "my-helper" "x = 1")
                 '("MyHelper" . "module MyHelper where\n\nx = 1\n")))
  (should (equal (ob-purescript--prepare-use-module
                  "ignored" "module Explicit.Name where\nx = 1")
                 '("Explicit.Name" . "module Explicit.Name where\nx = 1"))))

(ert-deftest ob-purescript-test-fp-block-contents-result-type ()
  (with-temp-buffer
    (org-mode)
    (insert "#+name: Present\n#+begin_src purescript\nx = 1\n#+end_src\n")
    (let ((ok-res (ob-purescript--block-contents "Present"))
          (err-res (ob-purescript--block-contents "MissingBlock")))
      (should (eq (car ok-res) 'ok))
      (should (string-match-p "x = 1" (cdr ok-res)))
      (should (eq (car err-res) 'err))
      (should (stringp (cdr err-res))))))

(ert-deftest ob-purescript-test-prepare-source-modes ()
  ;; Output mode with leading import hoisted
  (let ((src (ob-purescript--prepare-source
              "import Data.Array as Array\nlogShow (Array.reverse [1, 2])"
              '((:result-params "output"))
              "Main")))
    (should (string-match-p "\\`module Main where" src))
    (should (string-match-p "import Data\\.Array as Array" src))
    (should (string-match-p "main :: Effect Unit\nmain = do\n  logShow" src)))
  ;; Value mode wraps in logShow
  (let ((src (ob-purescript--prepare-source
              "1 + 2"
              '((:result-params "value"))
              "Main")))
    (should (string-match-p "main = logShow (\n  1 \\+ 2\n)" src)))
  ;; Full module preserved
  (let ((src (ob-purescript--prepare-source
              "module Main where\nimport Prelude\nmain = pure unit"
              '((:result-params "output"))
              "Main")))
    (should (string-prefix-p "module Main where\nimport Prelude\nmain = pure unit" src))))

(ert-deftest ob-purescript-test-per-block-executable ()
  (should (assq 'executable org-babel-header-args:purescript))
  ;; Path normalization: expand ~ and paths with /, keep bare names on PATH
  (should (equal (ob-purescript--normalize-executable "googoo") "googoo"))
  (should (equal (ob-purescript--normalize-executable "~/bin/googoo")
                 (expand-file-name "~/bin/googoo")))
  (should (null (ob-purescript--normalize-executable nil)))
  (should (null (ob-purescript--normalize-executable "")))
  ;; Spec parsing & executable resolution
  (let* ((cfg (ob-purescript--current-config))
         (spec (ob-purescript--parse-spec
                "log \"hi\""
                '((:result-params "output")
                  (:executable . "~/code/repos/iris-go-backend/target/release/googoo"))
                cfg nil)))
    (should (equal (ob-purescript-spec-executable spec)
                   (expand-file-name "~/code/repos/iris-go-backend/target/release/googoo")))
    (should (equal (ob-purescript--resolve-executable
                    'iris (ob-purescript-spec-executable spec) cfg)
                   (expand-file-name "~/code/repos/iris-go-backend/target/release/googoo")))
    (should (equal (ob-purescript--resolve-executable 'iris nil cfg)
                   (ob-purescript-config-iris-exe cfg))))
  ;; Workspace key isolates custom executables without changing default keys
  (let ((default-key (ob-purescript--workspace-key '("console" "effect" "prelude") "85.6.0"))
        (custom-key (ob-purescript--workspace-key '("console" "effect" "prelude") "85.6.0"
                                                  "/opt/googoo")))
    (should (equal default-key
                   (ob-purescript--workspace-key '("console" "effect" "prelude") "85.6.0" nil)))
    (should-not (equal default-key custom-key))
    (should (string-match-p "\\`[a-z][a-z0-9-]*\\'" custom-key)))
  ;; End-to-end invocation of a custom per-block :executable script
  (let* ((tmp-dir (make-temp-file "ob-ps-exec-test-" t))
         (fake-exe (expand-file-name "fake-googoo" tmp-dir))
         (cache-dir (expand-file-name "cache" tmp-dir)))
    (unwind-protect
        (progn
          (with-temp-file fake-exe
            (insert "#!/bin/sh\nprintf 'ran-with:%s\\n' \"$*\"\n"))
          (set-file-modes fake-exe #o755)
          (let ((ob-purescript-cache-dir cache-dir)
                (ob-purescript-package-set "85.6.0"))
            (let ((out (org-babel-execute:purescript
                        "log \"hi\""
                        `((:result-params "output")
                          (:runner . "iris")
                          (:executable . ,fake-exe)))))
              (should (string-match-p "ran-with:run --quiet --color never --main Main"
                                      out)))))
      (delete-directory tmp-dir t))))

(ert-deftest ob-purescript-test-e2e-iris ()
  (skip-unless (executable-find ob-purescript-iris-executable))
  (let ((ob-purescript-runner 'iris))
    ;; Basic output block
    (should (equal (string-trim
                    (org-babel-execute:purescript
                     "log \"hello ob-purescript\""
                     '((:result-params "output"))))
                   "hello ob-purescript"))
    ;; Value mode pure expression
    (should (equal (string-trim
                    (org-babel-execute:purescript
                     "map (_ * 2) [1, 2, 3]"
                     '((:result-params "value"))))
                   "[2,4,6]"))
    ;; External dependency + :var
    (should (equal (string-trim
                    (org-babel-execute:purescript
                     "import Data.Array as Array\nlogShow (Array.reverse nums)"
                     '((:result-params "output")
                       (:deps . "arrays")
                       (:var . (nums . (10 20 30))))))
                   "[30,20,10]"))
    ;; Multi-block :use inside an Org buffer
    (with-temp-buffer
      (org-mode)
      (insert "#+name: Helper\n"
              "#+begin_src purescript\n"
              "import Prelude\n"
              "double :: Int -> Int\n"
              "double x = x * 2\n"
              "#+end_src\n\n"
              "#+begin_src purescript :use Helper\n"
              "import Helper (double)\n"
              "logShow (double 21)\n"
              "#+end_src\n")
      (goto-char (point-max))
      (re-search-backward "logShow")
      (let* ((info (org-babel-get-src-block-info 'no-eval))
             (res (org-babel-execute:purescript (nth 1 info) (nth 2 info))))
        (should (equal res 42))))))

(provide 'ob-purescript-test)
;;; ob-purescript-test.el ends here
