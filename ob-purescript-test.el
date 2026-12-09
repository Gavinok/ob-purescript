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
