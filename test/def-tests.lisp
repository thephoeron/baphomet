;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: BAPHOMET/TEST; Base: 10 -*- file: test/def-tests.lisp
;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet/test)

;;; DEF:DEFINER is tested by evaluating forms read in the scratch package,
;;; where DEF:DEFINER interns the DEFINER variable its clauses refer to.

(defun define-definer (name &key (options "(#\\e)") (clauses ""))
  "Evaluate a DEF:DEFINER form for NAME, a string, in the scratch package."
  (evaluate (read-scratch (format nil "(def:definer ~a ~a (baphomet:=> ~a (x) t) ~a)"
                                  name options name clauses))))

(defvar *probe* nil)

(defparameter *defun-expander*
  "(:expander `(defun ,(baphomet:name-of definer) ,@(baphomet:forms-of definer)))")

(deftest definer-end-to-end (:suite def :claim "DEF:DEFINER makes a type-package, a definer class and a DEF macro that uses them")
  (let* ((name (symbol-name (fresh-name "gizmo")))
         (function (fresh-name "gfn")))
    (expect-equal (intern name :def) (define-definer name :clauses *defun-expander*))
    (let ((package (find-package name)))
      (expect package)
      ;; Sorted: the order of PACKAGE-NICKNAMES is up to the implementation.
      (expect-equal (sort (list (format nil "COMMON-LISP.TYPES.~a" name) (format nil "CL.TYPE.~a" name)) #'string<)
                    (and package (sort (copy-list (package-nicknames package)) #'string<)))
      (expect (member (find-package :baphomet) (and package (package-use-list package)))))
    (expect (externalp (intern name :def)))
    (let ((class (baphomet:get-definer name :baphomet/test-scratch)))
      (expect-equal (scratch-symbol (format nil "~a-DEFINER" name)) (class-name class))
      (expect (typep class 'baphomet:definer-class))
      (expect-equal '(#\e) (baphomet:available-definer-options (make-instance class))))
    (evaluate (read-scratch (format nil "(def::~a (:e) (baphomet:=> ~a (x) t) (x) (* 2 x))" name function)))
    (expect-equal 42 (funcall function 21))))

(deftest definer-instance (:suite def :claim "A DEF macro's instance holds its name, options, signature and forms")
  (let* ((name (symbol-name (fresh-name "probe")))
         (seen nil))
    (define-definer name :clauses "(:expander (setf (symbol-value 'baphomet/test::*probe*) definer) nil)")
    (evaluate (read-scratch (format nil "(def::~a (:e) (baphomet:=> thing (a b) integer) (a b) (+ a b))" name)))
    (setf seen *probe*)
    (expect (typep seen 'baphomet:definer))
    (when (typep seen 'baphomet:definer)
      (expect-equal (read-scratch "thing") (baphomet:name-of seen))
      (expect-equal (read-scratch "((a b) (+ a b))") (baphomet:forms-of seen))
      (expect-equal '(#\E) (baphomet:options-of seen) :description "the option letters, as characters")
      (let ((signature (baphomet:signature-of seen)))
        (expect-equal 'baphomet:=> (baphomet:signature-eval-op signature))
        (expect-equal (read-scratch "thing") (baphomet:signature-name signature))
        (expect-equal (read-scratch "(a b)") (baphomet:signature-typed-lambda-list signature))
        (expect-equal 'integer (baphomet:signature-return-type signature))))))

(deftest definer-without-export (:suite def :claim "Without the e option, the DEF macro isn't exported")
  (let ((name (symbol-name (fresh-name "quiet"))))
    (define-definer name :options "()" :clauses *defun-expander*)
    (expect (find-symbol name :def))
    (expect (not (externalp (intern name :def))))))

(deftest definer-initializer (:suite def :claim "An :INITIALIZER clause replaces the default option check")
  (let ((name (symbol-name (fresh-name "picky"))))
    (define-definer name :clauses (concatenate 'string "(:initializer (error \"refused\")) " *defun-expander*))
    (expect-signals error (macroexpand-1 (read-scratch (format nil "(def::~a () (baphomet:=> p (x) t) (x) x)" name))))))

(deftest definer-errors (:suite def :claim "DEF:DEFINER refuses CL names and bad option letters, and its macro needs an :EXPANDER")
  (expect-signals error (macroexpand-1 '(def:definer list () ())))
  (expect-signals error (macroexpand-1 '(def:definer nil () ())))
  (expect-signals error (macroexpand-1 '(def:definer "widget" () ())))
  (let ((name (symbol-name (fresh-name "gadget"))))
    (define-definer name :clauses *defun-expander*)
    (expect-signals error (macroexpand-1 (read-scratch (format nil "(def::~a (:x) (baphomet:=> g (x) t) (x) x)" name)))))
  (let ((name (symbol-name (fresh-name "bare"))))
    (define-definer name :options "()")
    (expect-signals error (macroexpand-1 (read-scratch (format nil "(def::~a () (baphomet:=> g (x) t) (x) x)" name))))))

(deftest fexpr (:suite def :trials 10 :claim "DEF:FEXPR defines a macro that passes its unevaluated arguments to APPLY-NAME")
  (let ((name (fresh-name "fx")))
    (evaluate `(def:fexpr ,name (args) (length args)))
    (with-factors ((forms (list-of (one-of (list 1 'undefined-variable '(no-such-function) "s")) :max-length 6)))
      (expect-equal (length forms) (evaluate `(,name ,@forms))))
    (expect (fboundp (scratch-symbol (concatenate 'string "APPLY-" (symbol-name name)))))))

(deftest fexpr-environment (:suite def :trials 20 :claim "With a second parameter, DEF:FEXPR passes the call's environment, and FEXPR-EVAL reads and sets the caller's lexical variables that the arguments name")
  (let ((name (fresh-name "fxenv")))
    (evaluate `(def:fexpr ,name (args env) (baphomet:fexpr-eval (first args) env)))
    (with-factors ((a (integers -1000 1000))
                   (b (integers -1000 1000)))
      #+(or sbcl lispworks ccl clozure)
      (progn
        (expect-equal (+ a b) (evaluate `(let ((x ,a) (y ,b)) (,name (+ x y)))))
        (expect-equal b (evaluate `(let ((x ,a)) (,name (setq x ,b)) x)))
        (expect-equal (* 2 a) (funcall (compile nil `(lambda () (let ((x ,a)) (,name (* x 2))))))))
      (expect-equal (+ a b) (evaluate `(,(scratch-symbol (concatenate 'string "APPLY-" (symbol-name name))) '((+ ,a ,b))))))))

(defclass printed () ())

(deftest print-object-method (:suite def :claim "DEF:PRINT-OBJECT-METHOD defines an unreadable PRINT-OBJECT method")
  (eval '(def:print-object-method (printed :identity nil) (self stream)
          (write-string "plain" stream)))
  ;; STRING-EQUAL: ECL prints the type's name in lower case.
  (expect-equal "#<PRINTED plain>" (let ((*package* (find-package :baphomet/test))) (prin1-to-string (make-instance 'printed)))
                :test #'string-equal)
  (eval '(def:print-object-method (printed :identity nil :type nil :package :keyword) (self)
          (prin1 'car)))
  (expect-equal "#<COMMON-LISP:CAR>" (let ((*package* (find-package :baphomet/test))) (prin1-to-string (make-instance 'printed))))
  (eval '(def:print-object-method (printed :identity nil :type nil) (self)
          "Documented."
          (prin1 'car)))
  (expect-equal "#<CAR>" (let ((*package* (find-package :baphomet/test))) (prin1-to-string (make-instance 'printed)))))
