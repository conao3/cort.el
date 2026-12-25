;;; cort.el --- Simplify extended unit test framework  -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2019 Naoya Yamashita <conao3@gmail.com>

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: test lisp
;; Version: 7.2.0
;; URL: https://github.com/conao3/cort.el
;; Package-Requires: ((emacs "24.1") (ansi "0.4.1") (cl-lib "0.7.1"))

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

;; Simplify extended unit test framework.

;;; Code:

(require 'cl-lib)
(require 'macroexp)
(require 'ansi)
(require 'ansi-color)

(defgroup cort nil
  "Simplify elisp test framework."
  :group 'lisp)

(defcustom cort-silence nil
  "Do test with silence.
Output just dot when success test."
  :group 'cort
  :type 'boolean)

(defvar cort-test-cases nil
  "Test list such as ((TEST-NAME VALUE)...).")

(defconst cort--report-buffer "*Cort Results*")


;;; functions

(defun cort--alist-get (key alist &optional default)
  "Find the first element of ALIST whose `car' equals KEY and return its `cdr'.
If KEY is not found in ALIST, return DEFAULT.
For backward compatibility, TESTFN is always `eq'.

This function is `alist-get' polifill for Emacs < 25.1."
  (declare (indent 1))
  (let ((x (assq key alist)))
    (if x (cdr x) default)))

(defun cort--string-trim (str)
  "Trim STR of leading and trailing space like strings.

TRIM-LEFT and TRIM-RIGHT default to \"[ \\t\\n\\r]+\".
Original function is `string-trim'.
This function is polyfill for Emacs<24.4."
  (replace-regexp-in-string "\\`[ \t\n\r]*\\|[ \t\n\r]*\\'" "" str))

(defsubst cort-pp (sexp)
  "Return pretty printed SEXP string."
  (if (stringp sexp)
      sexp
    (replace-regexp-in-string "\n+$" "" (pp-to-string sexp))))


;;; Polifill

(defun cort--autoload-do-load (fundef &optional funname macro-only)
  "Polifill function for `autoload-do-load'.
Please see original function for FUNDEF, FUNNAME, MACRO-ONLY usage."
  (if (or (not (consp fundef)) (not (eq 'autoload (car fundef))))
      fundef
    (let ((kind (nth 4 fundef)))
      (if (and (eq macro-only 'macro)
               (not (or (eq kind t) (eq kind 'macro))))
          fundef
        (when purify-flag
          (error "Attempt to autoload %s while preparing to dump" (symbol-name funname)))
        ;; FIXME: Revert partially performed definitions if loading fails.
        (let ((noerror (if (or (eq kind t) (eq kind 'macro)) nil macro-only)))
          (load (cadr fundef) noerror t nil t))
        (if (null funname)
            nil
          (let ((fun (indirect-function funname)))
            (if (equal fun fundef)
                (error "Autoloading file %s failed to define function %s"
                       (caar load-history)
                       (symbol-name funname))
              fun)))))))

(defun cort--autoloadp (object)
  "Non-nil if OBJECT is an autoload.
see `autoloadp'."
  (eq 'autoload (car-safe object)))

(defun cort--macrop (object)
  "Non-nil if and only if OBJECT is a macro.
see `macrop'."
  (let ((def (indirect-function object)))
    (when (consp def)
      (or (eq 'macro (car def))
          (and (cort--autoloadp def) (memq (nth 4 def) '(macro t)))))))

(defun cort---macroexpand-1 (form &optional environment)
  "Polifill function for `macroexpand-1'.
Please see original function for FORM, ENVIRONMENT usage."
  (cond
   ((consp form)
    (let* ((head (car form))
           (env-expander (assq head environment)))
      (if env-expander
          (if (cdr env-expander)
              (apply (cdr env-expander) (cdr form))
            form)
        (if (not (and (symbolp head) (fboundp head)))
            form
          (let ((def (cort--autoload-do-load (symbol-function head) head 'macro)))
            (cond
             ;; Follow alias, but only for macros, otherwise we may end up
             ;; skipping an important compiler-macro (e.g. cl--block-wrapper).
             ((and (symbolp def) (cort--macrop def)) (cons def (cdr form)))
             ((not (consp def)) form)
             (t
              (if (eq 'macro (car def))
                  (apply (cdr def) (cdr form))
                form))))))))
   (t form)))

(defalias 'cort--macroexpand-1
  (if (fboundp 'macroexpand-1) 'macroexpand-1 'cort---macroexpand-1))


;;; deftest

(defun cort--error-check-form (conditions form)
  "Return code to check that FORM signals one of CONDITIONS."
  (when (eq (car-safe conditions) 'quote)
    (setq conditions (cadr conditions)))
  `(condition-case nil
       (ignore ,form)
     (,conditions t)))

(defun cort--thunk-form (form)
  "Return code for a function of no arguments that evaluates FORM.
If expanding FORM signals an error, the function signals it when called,
so that the error belongs to the test case and not to its definition."
  (condition-case nil
      (progn
        (macroexpand-all form macroexpand-all-environment)
        `(lambda () ,form))
    (error `(lambda () (eval ',form t)))))

(defun cort--register-tests (name case-list)
  "Replace the definition for NAME.
CASE-LIST holds the new cases in declaration order."
  (let* ((same-definition
          (lambda (test)
            (let ((definition (nthcdr 8 test)))
              (and definition (eq (car definition) name)))))
         (position (cl-position-if same-definition cort-test-cases))
         (tests (nreverse case-list)))
    (setq cort-test-cases
          (if position
              (append (cl-subseq cort-test-cases 0 position)
                      tests
                      (cl-remove-if same-definition
                                    (nthcdr position cort-test-cases)))
            (nconc tests cort-test-cases)))))

(defmacro cort-deftest (name testlst)
  "Define or replace the test cases for NAME.
TESTLST evaluates at macro expansion time to a list of test forms.
A comparison has the form (:COMPFUN GIVEN EXPECT BEFOREFN AFTERFN).
An error test has the form (:cort-error EXPECTED-ERROR FORM).
A no-error test has the form (:cort-ok FORM).
The `:error' keyword is an alias for `:cort-error'."
  (declare (indent 1))
  (let* ((count 0)
         (testlst* (eval testlst))
         (suffixp (< 1 (length testlst*))))
    `(cort--register-tests
      ',name
      (list
       ,@(mapcar (lambda (test)
                   (setq count (1+ count))
                   (let* ((test-name (if suffixp
                                         (make-symbol (format "%s-%s" name count))
                                       name))
                          (method (nth 0 test))
                          (given (nth 1 test))
                          (expect (nth 2 test))
                          (before (nth 3 test))
                          (after (nth 4 test))
                          ;; The longer form can still call a user comparator.
                          (okp (and (eq method :cort-ok) (null (cddr test)))))
                     `(list ',test-name ',method ',given ',expect
                            ,(if (eq (car-safe before) 'lambda)
                                 `(function ,before)
                               `',before)
                            ,(if (eq (car-safe after) 'lambda)
                                 `(function ,after)
                               `',after)
                            ,@(cond
                               ((memq method '(:cort-error :error))
                                `(nil ,(cort--thunk-form
                                        (cort--error-check-form given expect))))
                               (okp `(,(cort--thunk-form given) nil))
                               (t `(,(cort--thunk-form given)
                                    ,(cort--thunk-form expect))))
                            ',name ,@(when okp '(t)))))
                 testlst*)))))


;;; generate

(defvar cort-generate-fn
  '((:cort-ok . (lambda (elm)
                  (if (cdr elm)
                      `(:cort-ok ,(car elm) ,(cadr elm))
                    `(:cort-ok ,(car elm)))))
    (:macroexpand . (lambda (elm)
                      `(:equal
                        (cort--macroexpand-1 ',(car elm))
                        ',(cadr elm))))
    (:shell-command . (lambda (elm)
                        `(:string=
                          (cort--string-trim
                           (shell-command-to-string ,(car elm)))
                          ',(cadr elm))))
    (:string-match . (lambda (elm)
                         `(:string-match ,(cadr elm) ,(car elm))))
    (:string-match-p . (lambda (elm)
                         `(:string-match-p ,(cadr elm) ,(car elm))))))

(defmacro cort-generate (op form)
  "Return `cort-deftest' compare by OP for FORM."
  (declare (indent 1))
  (let ((fn (or (cort--alist-get op cort-generate-fn)
                (lambda (elm)
                  `(,op ,(car elm) ,(cadr elm))))))
    `',(mapcar fn (eval form))))

(defmacro cort-generate-with-hook (op beforefn afterfn form)
  "Return `cort-deftest' compare by OP for FORM.
Eval BEFOREFN and AFTERFN."
  (declare (indent 1))
  (let ((fn (or (cort--alist-get op cort-generate-fn)
                (lambda (elm)
                  `(,op ,(car elm) ,(cadr elm))))))
    `'((:eq nil nil ,beforefn)
       ,@(mapcar fn (eval form))
       (:eq nil nil ,afterfn))))

(defmacro cort-generate--macroexpand-let (letform form)
  "Return `cort-deftest' compare by `equal' for NAME, LETFORM FORM.

Example:
  (cort-deftest-with-macroexpand-let leaf/leaf
      ((leaf-expand-leaf-protect t))
    \='(((prog1 \='leaf
         (leaf-handler-leaf-protect leaf
           (leaf-init)))
       (leaf leaf
         :config (leaf-init)))))

   => (cort-deftest leaf/leaf
        \='((:equal
           \='(let ((leaf-expand-leaf-protect t))
             (macroexpand-1
              \='(leaf leaf
                 :config (leaf-init))))
           (prog1 \='leaf
              (leaf-handler-leaf-protect leaf
                (leaf-init))))))"
  `',(mapcar (lambda (elm)
               `(:equal
                 (let ,letform (macroexpand-1 ',(car elm)))
                 ',(cadr elm)))
             (cadr form)))

(defmacro cort-deftest-generate (name op form)
  "Define test named as NAME for FORM compare with OP."
  (declare (indent 2))
  `(cort-deftest ,name
     (cort-generate ,op
       ,form)))

(defmacro cort-deftest-generate-with-hook (name op beforefn afterfn form)
  "Define test named as NAME for FORM compare with OP.
Eval BEFOREFN and AFTERFN."
  (declare (indent 2))
  `(cort-deftest ,name
     (cort-generate-with-hook ,op
       ,beforefn
       ,afterfn
       ,form)))


;;; main

(defun cort-test-prune ()
  "Prune all test."
  (interactive)
  (setq cort-test-cases nil)
  (message "prune tests completed."))

(defun cort--diff (returned expected)
  "Return a unified diff for RETURNED and EXPECTED, if available."
  (let ((diff (executable-find "diff"))
        returned-file expected-file)
    (when diff
      (unwind-protect
          (progn
            (setq returned-file (make-temp-file "cort-returned-")
                  expected-file (make-temp-file "cort-expected-"))
            (with-temp-file returned-file
              (insert (cort-pp returned) "\n"))
            (with-temp-file expected-file
              (insert (cort-pp expected) "\n"))
            (with-temp-buffer
              (when (eq 1 (call-process diff nil t nil "-u"
                                        "-L" "Returned" "-L" "Expected"
                                        returned-file expected-file))
                (buffer-string))))
        (when returned-file (delete-file returned-file))
        (when expected-file (delete-file expected-file))))))

(defun cort-test-run-1 ()
  "Execute and report each test in `cort-test-cases'.
Return the total, failed and errored counts as a list."
  (let ((testc  (length cort-test-cases))
        (failc  0)
        (errorc 0)
        (dots 0))
    (dolist (test (reverse cort-test-cases)
                  (list testc failc errorc))
      (let* ((name   (nth 0 test))
             (method (nth 1 test))
             (given  (nth 2 test))
             (expect (nth 3 test))
             (beforefn (nth 4 test))
             (afterfn  (nth 5 test))
             (given-fn (nth 6 test))
             (expect-fn (nth 7 test))
             (method-errorp (memq method '(:cort-error :error)))
             (method-okp (and (eq method :cort-ok) (nth 9 test)))
             err-before err-after
             err res ret exp)
        (when beforefn
          (condition-case e (funcall beforefn) (error (setq err-before e))))

        (unless err-before
          (setq res
                (condition-case e
                    (cond
                     (method-errorp
                      (if expect-fn
                          (funcall expect-fn)
                        (eval (cort--error-check-form given expect))))
                     (method-okp
                      (funcall given-fn)
                      t)
                     (t
                      (setq ret (if given-fn (funcall given-fn) (eval given))
                            exp (if expect-fn (funcall expect-fn) (eval expect)))
                      (funcall (intern (substring (symbol-name method) 1)) ret exp)))
                  (error
                   (setq err e) nil))))

        (when afterfn
          (condition-case e (funcall afterfn res err ret exp) (error (setq err-after e))))

        (cond
         ((or err err-before err-after) (cl-incf errorc))
         ((not res) (cl-incf failc)))

        (if (and res (not err-after))
            (if (not cort-silence)
                (with-ansi-princ
                 (format "%s %s\n" (cyan "[PASSED]") name))
              (princ ".")
              (cl-incf dots)
              (when (<= 60 dots) (princ "\n") (setq dots 0)))
          (unless (= -1 dots) (princ "\n") (setq dots -1))

          (with-ansi-princ
           (if (or err err-before err-after)
               (format "%s %s\n" (magenta "<<ERROR>>") name)
             (format "%s %s\n" (red "[FAILED]") name)))

          (unless (or err-before res)
            (cond
             (method-errorp
              (with-ansi-princ
               (format "%s\n%s\n" (yellow "Given:") (cort-pp expect))
               (format "%s %s\n" (yellow "Expected-error:") (cort-pp given))
               (if err
                   (format "%s %s\n" (yellow "Unexpected-error:") (cort-pp err))
                 "No error was signaled.\n")))
             (method-okp
              (with-ansi-princ
               (format "%s\n%s\n" (yellow "Given:") (cort-pp given))
               (format "%s %s\n" (yellow "Unexpected-error:") (cort-pp err))))
             (t
              (with-ansi-princ
               (format "< Tested with %s >\n" (yellow (prin1-to-string method)))
               (format "%s\n%s\n" (yellow "Given:") (cort-pp given))
               (if err
                   (format "%s %s\n" (yellow "Unexpected-error:") (cort-pp err))
                 (format "%s\n%s\n" (yellow "Returned:") (cort-pp ret)))
               (if err
                   (format "%s\n%s\n" (yellow "Expected form:") (cort-pp expect))
                 (format "%s\n%s\n" (yellow "Expected:") (cort-pp exp)))
               (unless err
                 (let ((diff (cort--diff ret exp)))
                   (when diff (format "%s\n%s" (yellow "Diff:") diff))))))))
          (with-ansi-princ
           (when err-before
             (format "%s %s\n" (yellow "Error-before-hook:") (cort-pp err-before)))
           (when err-after
             (format "%s %s\n" (yellow "Error-after-hook:") (cort-pp err-after))))

          (princ "\n"))))))

(defun cort--run (report-p)
  "Run the test suite, print the summary, and signal any test failure.
If REPORT-P is non-nil, print the summary without signaling."
  (with-ansi-princ
   "\n"
   (yellow (format "Running %d tests..." (length cort-test-cases))) "\n"
   (format "%s\n" (emacs-version)))

  (let* ((res    (cort-test-run-1))
         (testc  (nth 0 res))
         (failc  (nth 1 res))
         (errorc (nth 2 res))
         (failed (or (< 0 failc) (< 0 errorc)))
         (summary (format "===== Run %2d Tests, %2d Expected, %2d Failed, %2d Errored on Emacs-%s ====="
                          testc (- testc failc errorc) failc errorc emacs-version)))
    (princ "\n\n")
    (setq summary (with-ansi (if failed (red summary) (blue summary)) "\n\n"))
    (prog1 (princ summary)
      (when (and failed (not report-p))
        (error "%s" summary)))))

;;;###autoload
(defun cort-test-run ()
  "Run the test suite and display a results buffer when called interactively.
In batch or from Lisp, print results and signal an error if any test
fails or errors."
  (interactive)
  (if (and (not noninteractive) (called-interactively-p 'interactive))
      (let ((output (with-output-to-string (cort--run t)))
            (buffer (get-buffer-create cort--report-buffer)))
        (with-current-buffer buffer
          (special-mode)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert output)
            (ansi-color-apply-on-region (point-min) (point-max))
            (goto-char (point-min))))
        (pop-to-buffer-same-window buffer))
    (cort--run nil)))

(defun cort-test-run-silence ()
  "Run all test with silence."
  (let ((cort-silence t))
    (cort-test-run)))

(provide 'cort)
;;; cort.el ends here
