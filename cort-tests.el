;;; cort-tests.el --- cort test file       -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2019 Naoya Yamashita <conao3@gmail.com>

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/cort.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; cort-test test file

;;; Code:

(require 'cort)

(defun quote-a ()
  "Return the symbol a."
  'a)

(defvar cort-test-var 'a "Fixture value for the simple tests.")
(defvar cort-var nil "Fixture value for direct hooks.")
(defvar cort-var2 nil "Fixture value for generated hooks.")
(defvar cort-var3 nil "Fixture value for hooks in generated test definitions.")

(cort-deftest simple
  '((:equal cort-test-var
            'a)
    (:= 100
        100)))

(cort-deftest quote-a
  '((:eq 'a 'a)
    (:eq (quote-a) 'a)
    (:eq 'a (quote-a))
    (:eq (quote-a) (quote-a))))

(cort-deftest arith
  '((:= (+ 4 5)   9)
    (:= (- 4 5)   -1)
    (:= (* 4 5)   20)
    (:= (/ 4 5)   0)
    (:= (/ 4.0 5) 0.8)
    (:= (mod 4 5) 4)
    (:< 40 42)))

(cort-deftest string-concat
  '((:string= (concat "aaa" "bbb") "aaabbb")
    (:string= (mapconcat #'identity '("aaa" "bbb" "ccc") ",")
              "aaa,bbb,ccc")))

(cort-deftest string-split
  '((:equal (split-string "aaa,bbb,ccc" ",") '("aaa" "bbb" "ccc"))))

(cort-deftest string-length
  '((:= (length "asdfg")  5)
    (:= (length "あいうえお")  5)
    (:= (string-width "あいうえお") 10)))

(cort-deftest string-pickup
  '((:string= (substring "abcdef" 0 2)  "ab")
    (:string= (substring "abcdef" 0 -2) "abcd")
    (:string= (substring "abcdef" 0 -1) "abcde")
    (:string= (substring "abcdef" 2)    "cdef")))

(cort-deftest string-serch
  '((:= (string-match "bc" "abcd") 1)))

(cort-deftest err
  '((:cort-error 'void-function (funcall (make-symbol "undefined-function") 'a))
    (:cort-error 'error (funcall (make-symbol "undefined-function") 'a))
    (:cort-error 'arith-error (/ 1 0))
    (:cort-error 'void-variable (symbol-value (make-symbol "unbound-variable")))))

(cort-deftest generate
  (cort-generate :equal
    '(((+ 4 5) 9)
      ((- 4 5) -1))))

(when (version<= "25.1" emacs-version)
  (cort-deftest generate-macroexpand
    (cort-generate :macroexpand
      '(((defun test ()
           (message "test"))
         (defalias 'test
           (function
            (lambda nil
              (message "test")))))))))

(cort-deftest generate-shell
  (cort-generate :shell-command
    '(("expr 1 + 10"
       "11")
      ("printf \"\\n\\n\\t \\nhello world\\n\\t\\n \\n\""
       "hello world"))))

(cort-deftest-generate deftest-generate :equal
  '(((+ 4 5) 9)
    ((- 4 5) -1)))

(cort-deftest-generate deftest-generate-string-match :string-match-p
  '(("emacs-27.1" "emacs-[0-9]+\\.[0-9]+")))

(cort-deftest hook
  '((:equal cort-var 'cort-test           ; (2) could use cort-var
            (lambda ()
              (setq cort-var 'cort-test)) ; (1) set cort-var
            (lambda (&rest _args)
              (setq cort-var 0)))         ; (3) reset cort-var
    (:equal cort-var 0)))                 ; (4) now cort-var is 0

(cort-deftest hook-generate
  `(,@(cort-generate-with-hook :equal
        (lambda ()
          (setq cort-var2 'cort-test))
        (lambda ()
          (setq cort-var2 0))
        '((cort-var2 'cort-test)))
    (:equal cort-var2 0)))

(cort-deftest-generate-with-hook cort-generate-with-hook :equal
  (lambda ()
    (setq cort-var3 'cort-test))
  (lambda ()
    (setq cort-var3 0))
  '((cort-var3 'cort-test)))

(cort-deftest cort-generate-with-hook-after-check
  '((:equal cort-var3 0)))

(cort-deftest lexical-evaluation
  '((:equal
     (let ((cort-test-cases nil)
           (value "outer"))
       (cort-deftest lexical-fixture
         '((:string= value "inner"
                     (lambda () (setq value "inner"))
                     (lambda (_result _error _returned _expected)
                       (setq value "after")))
           (:equal value "after")
           (:error arith-error
                   (if (equal value "after") (/ 1 0) nil))))
       (let (counts)
         (with-output-to-string (setq counts (cort-test-run-1)))
         counts))
     '(3 0 0))))

(cort-deftest error-report
  '((:equal
     (let ((cort-test-cases '((legacy-pass :cort-error 'error (error "Legacy"))))
           counts)
       (cort-deftest error-fixture
         '((:cort-error 'error 'truthy)
           (:error 'error nil)
           (:cort-error 'arith-error (error "Unexpected"))))
       (let ((output (with-output-to-string (setq counts (cort-test-run-1)))))
         (list counts
               (and (string-match-p "No error was signaled" output) t)
               (and (string-match-p "Unexpected-error:" output) t))))
     '((4 2 1) t t))))

(defmacro cort-tests--reject (value)
  "Signal an error for VALUE during macro expansion."
  (error "Rejected value: %S" value))

(cort-deftest macro-expansion-errors
  '((:equal
     (let ((cort-test-cases nil)
           counts)
       (cort-deftest before '((:= 1 1)))
       (cort-deftest rejected
         '((:cort-error 'error (cort-tests--reject "expected"))
           (:equal (cort-tests--reject "given") nil)
           (:equal nil (cort-tests--reject "expect"))
           (:cort-ok (cort-tests--reject "ok"))))
       (cort-deftest after '((:= 2 2)))
       (let ((output (ansi-color-apply
                      (with-output-to-string (setq counts (cort-test-run-1))))))
         (list counts
               (mapcar (lambda (pattern) (and (string-match-p pattern output) t))
                       '("^\\[PASSED\\] rejected-1$"
                         "^<<ERROR>> rejected-2$"
                         "^Unexpected-error: (error \"Rejected value: \\\\\"given"
                         "^<<ERROR>> rejected-3$"
                         "^Unexpected-error: (error \"Rejected value: \\\\\"expect"
                         "^<<ERROR>> rejected-4$"
                         "^Unexpected-error: (error \"Rejected value: \\\\\"ok"
                         "^\\[PASSED\\] after$")))))
     '((6 0 3) (t t t t t t t t)))))

(cort-deftest hook-errors
  '((:equal
     (let ((cort-test-cases nil)
           (ran-body nil)
           (ran-cleanup nil)
           counts)
       (cort-deftest hook-fixture
         '((:equal (setq ran-body t) t
                   (lambda () (error "Setup"))
                   (lambda (&rest _) (setq ran-cleanup t)))
           (:equal 1 1 nil (lambda (&rest _) (error "Cleanup")))))
       (let ((output (with-output-to-string (setq counts (cort-test-run-1)))))
         (list counts ran-body ran-cleanup
               (and (string-match-p "Error-before-hook:" output) t)
               (and (string-match-p "Error-after-hook:" output) t))))
     '((2 0 2) nil t t t))))

(cort-deftest comparison-diff
  '((:equal
     (let ((cort-test-cases nil)
           counts)
       (cort-deftest diff-fixture
         '((:string= "alpha\nold\nomega" "alpha\nnew\nomega")))
       (let ((output (with-output-to-string (setq counts (cort-test-run-1)))))
         (list counts
               (or (not (executable-find "diff"))
                   (and (string-match-p "--- Returned\n[+][+][+] Expected" output)
                        (string-match-p "^-old\n[+]new$" output) t)))))
     '((1 1 0) t))))

(cort-deftest redefine-tests
  '((:equal
     (let ((cort-test-cases nil)
           ran)
       (cort-deftest reload-fixture-1
         '((:eq (push 'first ran) ran)))
       (cort-deftest reload-fixture
         '((:eq (push 'old-first ran) ran)
           (:eq (push 'old-second ran) ran)
           (:eq (push 'old-third ran) ran)))
       (cort-deftest reload-neighbor
         '((:eq (push 'last ran) ran)))
       (cort-deftest reload-fixture
         '((:eq (push 'new-first ran) ran)
           (:eq (push 'new-second ran) ran)))
       (let (counts)
         (with-output-to-string (setq counts (cort-test-run-1)))
         (list counts (reverse ran))))
     '((4 0 0) (first new-first new-second last)))
    (:equal
     (let ((cort-test-cases nil))
       (cort-deftest reload-fixture
         '((:eq 'old 'old) (:eq 'old 'old)))
       (cort-deftest reload-fixture '((:eq 'single 'single)))
       (let ((after-single (mapcar #'car cort-test-cases)))
         (cort-deftest reload-fixture nil)
         (list after-single cort-test-cases)))
     '((reload-fixture) nil))))

(cort-deftest no-error-assertion
  '((:cort-ok nil)
    (:equal
     (let ((cort-test-cases nil)
           ran counts)
       (cl-letf (((symbol-function 'cort-ok) #'equal))
         (cort-deftest fixture
           '((:cort-ok (push 'ran-once ran))
             (:cort-ok 'comparison 'comparison)))
         (cort-deftest generated-comparison
           (cort-generate :cort-ok '((nil nil))))
         (with-output-to-string (setq counts (cort-test-run-1))))
       (list counts ran))
     '((3 0 0) (ran-once)))))

(cort-deftest no-error-generation
  (cort-generate :cort-ok
    '((nil)
      ((substring "string" 1)))))

(cort-deftest comparison-without-diff
  '((:equal
     (let ((cort-test-cases nil)
           (exec-path nil))
       (cort-deftest fixture
         '((:equal 'actual (identity 'wanted))))
       (let ((output (ansi-color-apply (with-output-to-string (cort-test-run-1)))))
         (and (string-match-p "^Expected:\nwanted$" output)
              (not (string-match-p "^Diff:" output)))))
     t)))

(defconst cort-tests--file (or load-file-name buffer-file-name)
  "File containing the test definitions to reload.")

(defun cort-tests--batch (&rest args)
  "Run a fresh batch Emacs with ARGS, returning its status and stdout."
  (with-temp-buffer
    (let ((status
           (apply #'call-process
                  (expand-file-name invocation-name invocation-directory)
                  nil '(t nil) nil
                  "-Q" "--batch"
                  "-L" (file-name-directory (locate-library "ansi"))
                  "-L" (file-name-directory (locate-library "cort"))
                  args)))
      (list status (ansi-color-apply (buffer-string))))))

(defun cort-tests--batch-report (failedp form &rest patterns)
  "Run FORM and check the batch status and report against PATTERNS.
Expect a nonzero exit status if FAILEDP is non-nil."
  (let* ((result (cort-tests--batch "-l" "cort" "--eval" (prin1-to-string form)
                                   "-f" "cort-test-run"))
         (status (car result))
         (output (cadr result)))
    (if (and (integerp status)
             (if failedp (/= 0 status) (= 0 status))
             (cl-every (lambda (pattern) (string-match-p pattern output)) patterns))
        t
      result)))

(cort-deftest batch-report
  '((:equal
     (cort-tests--batch-report
      nil
      '(cort-deftest no-error '((:cort-ok nil)))
      "^\\[PASSED\\] no-error$"
      "^===== Run +1 Tests, +1 Expected, +0 Failed, +0 Errored ")
     t)
    (:equal
     (cort-tests--batch-report
      t
      '(progn
         (cort-deftest comparison '((:equal 'actual (identity 'wanted))))
         (cort-deftest missing-error '((:cort-error 'error nil)))
         (cort-deftest wrong-error '((:cort-error 'arith-error (error "Wrong condition"))))
         (cort-deftest unexpected-error '((:cort-ok (error "Unexpected condition"))))
         (cort-deftest no-error '((:cort-ok nil))))
      "^\\[FAILED\\] comparison$"
      "^Expected:\nwanted$"
      "^\\[FAILED\\] missing-error$"
      "^No error was signaled\\.$"
      "^<<ERROR>> wrong-error$"
      "^Unexpected-error: (error \"Wrong condition\")$"
      "^<<ERROR>> unexpected-error$"
      "^Unexpected-error: (error \"Unexpected condition\")$"
      "^\\[PASSED\\] no-error$"
      "^===== Run +5 Tests, +1 Expected, +2 Failed, +2 Errored ")
     t)))

(cort-deftest reload-suite
  '((:equal
     (let* ((result
             (cort-tests--batch
              "-l" cort-tests--file
              "--eval"
              (prin1-to-string
               `(let ((before (mapcar (lambda (test) (symbol-name (car test)))
                                     cort-test-cases)))
                  (load ,cort-tests--file nil t t)
                  (unless (equal before
                                 (mapcar (lambda (test) (symbol-name (car test)))
                                         cort-test-cases))
                    (error "Reload changed the test names or order"))
                  (princ "Reload preserved all test cases\n")))))
            (output (cadr result)))
       (if (and (eq 0 (car result))
                (string-match-p "^Reload preserved all test cases$" output))
           t
         result))
     t)))

;; (provide 'cort-tests)

;;; cort-tests.el ends here
