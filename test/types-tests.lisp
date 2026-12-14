;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: BAPHOMET/TEST; Base: 10 -*- file: test/types-tests.lisp
;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet/test)

;;; Reference definitions, written independently of BAPHOMET's.

(defun reference-proper-list-p (x)
  (loop (cond ((null x) (return t))
              ((atom x) (return nil))
              (t (setf x (cdr x))))))

(defun reference-plist-p (x)
  (and (reference-proper-list-p x)
       (evenp (length x))
       (loop for (k) on x by #'cddr always (keywordp k))))

(defun dotted (list end)
  "LIST with its last cdr replaced by END (LIST if it is empty)."
  (if (null list) end (append list end)))

(defun lists ()
  "A generator of proper and dotted lists of small integers and keywords."
  (make-generator
   (lambda (prng)
     (let ((items (draw (list-of (one-of '(1 2 3 :a :b :c)) :max-length 6) prng)))
       (if (draw (booleans) prng) items (dotted items (draw (one-of '(9 :z "s")) prng)))))
   "proper and dotted lists"))

(deftest proper-list-matches-reference
    (:suite types :trials 200 :claim "PROPER-LIST-P agrees with a reference on proper and dotted lists")
  (with-factors ((x (lists)))
    (expect-equal (reference-proper-list-p x) (baphomet:proper-list-p x))))

(deftest proper-list-edges (:suite types :claim "NIL is a proper list; atoms, dotted and circular lists aren't")
  (expect (baphomet:proper-list-p nil))
  (expect (typep '(1 2 3) 'baphomet:proper-list))
  (expect (not (baphomet:proper-list-p '(1 . 2))))
  (expect (not (baphomet:proper-list-p 7)))
  (let ((circle (list 1 2 3)))
    (setf (cdr (last circle)) circle)
    (expect (not (baphomet:proper-list-p circle)))))

(deftest proper-list-element-type (:suite types :claim "(PROPER-LIST TYPE) is a non-empty proper list whose first element is of TYPE")
  (expect (baphomet:proper-list-p '(1 :a) 'integer))
  (expect (not (baphomet:proper-list-p '(:a 1) 'integer)))
  (expect (not (baphomet:proper-list-p '() 'integer)))
  (expect (not (baphomet:proper-list-p '(1 . 2) 'integer))))

(deftest property-list-matches-reference
    (:suite types :trials 200 :claim "PROPERTY-LIST-P agrees with a reference: even length, keyword keys, proper")
  (with-factors ((x (lists)))
    (expect-equal (reference-plist-p x) (baphomet:property-list-p x))))

(deftest property-list-edges (:suite types :claim "PROPERTY-LIST takes NIL and rejects odd lengths; its parameter types the first value")
  (expect (baphomet:property-list-p nil))
  (expect (baphomet:property-list-p '(:a 1 :b 2)))
  (expect (not (baphomet:property-list-p '(:a 1 :b))))
  (expect (not (baphomet:property-list-p '(a 1))))
  (expect (typep '(:a 1 :b x) '(baphomet:property-list integer)))
  (expect (not (typep '(:a x) '(baphomet:property-list integer)))))

(deftest association-list (:suite types :claim "ASSOCIATION-LIST-P accepts proper lists of conses, typed by the first entry")
  (expect (baphomet:association-list-p '((:a . 1) (b . 2))))
  (expect (baphomet:association-list-p '((:a . 1) nil)))
  (expect (baphomet:association-list-p nil))
  (expect (not (baphomet:association-list-p '((:a . 1) 2))))
  (expect (not (baphomet:association-list-p '(:a 1))))
  (expect (not (baphomet:association-list-p '((1 . 2)))) "key not a string designator")
  (expect (baphomet:association-list-p '((1 . 2)) 'integer 'integer))
  (expect (not (baphomet:association-list-p '((1 . :x)) 'integer 'integer))))

(deftest string-designator (:suite types :claim "STRING-DESIGNATOR-P holds for strings, symbols and characters only")
  (dolist (x '("s" sym :key #\c nil))
    (expect (baphomet:string-designator-p x)))
  (dolist (x '(1 (a) 1.5))
    (expect (not (baphomet:string-designator-p x)))))

(deftest eval-op-types (:suite types :claim "Every evaluation operator names a FUNCTION type")
  ;; SUBTYPEP may answer "can't tell" (false, false) for the list form of
  ;; FUNCTION (CLHS SUBTYPEP), and ABCL does for these, so only a definite
  ;; "no" fails.  Not (,OP * *): CLISP rejects * as an argument list.
  (flet ((not-refuted (type supertype)
           (multiple-value-bind (subtype-p certain) (subtypep type supertype)
             (or subtype-p (not certain)))))
    (dolist (op '(baphomet:eval-op baphomet:-> baphomet:<- baphomet:>> baphomet:=> baphomet:*> baphomet:<*>))
      (expect (not-refuted `(,op (fixnum) fixnum) 'function) (string op))
      (expect (not-refuted `(,op (fixnum) fixnum) '(function (fixnum) fixnum)) (string op)))))

(deftest eval-op-declaims (:suite types :claim "An evaluation-operator macro declaims the function's FTYPE")
  (let ((name (fresh-name "typed")))
    (evaluate `(baphomet:=> ,name (fixnum) fixnum))
    (evaluate `(defun ,name (x) (1+ x)))
    (expect-equal 3 (funcall name 2))
    (expect-equal `(baphomet:eval-op baphomet:-> ,name (fixnum) fixnum)
                  (macroexpand-1 `(baphomet:-> ,name (fixnum) fixnum)))
    (expect-equal `(declaim (ftype (baphomet:-> (fixnum) fixnum) ,name))
                  (macroexpand-1 `(baphomet:eval-op baphomet:-> ,name (fixnum) fixnum)))))

(deftest module-struct (:suite types :claim "MAKE-MODULE needs no arguments and starts with an empty symbol table")
  (let ((m (baphomet:make-module)))
    (expect (baphomet:module-p m))
    (expect-equal nil (baphomet:module-unit m))
    (expect-equal 0 (hash-table-count (baphomet:module-symspace m)))
    (setf (gethash "X" (baphomet:module-symspace m)) 1)
    (expect-equal 1 (gethash "X" (baphomet:module-symspace m)))))

(deftest signature-struct (:suite types :claim "SIGNATURE builds a named list that its accessors read")
  (let ((s (baphomet:signature 'baphomet:=> 'foo '(fixnum) 'fixnum)))
    (expect (baphomet:signature-p s))
    (expect (typep s 'baphomet:signature))
    (expect-equal 'baphomet:=> (baphomet:signature-eval-op s))
    (expect-equal 'foo (baphomet:signature-name s))
    (expect-equal '(fixnum) (baphomet:signature-typed-lambda-list s))
    (expect-equal 'fixnum (baphomet:signature-return-type s))
    (expect (not (baphomet:signature-p '(foo))))))

(deftest interface-struct (:suite types :claim "INTERFACE builds a named list of a name, module and signature")
  (let* ((m (baphomet:make-module))
         (s (baphomet:signature 'baphomet:=> 'foo '() t))
         (i (baphomet:interface "FOO" m s)))
    (expect (baphomet:interface-p i))
    (expect-equal "FOO" (baphomet:i-name i))
    (expect (eq m (baphomet:i-module i)))
    (expect-equal s (baphomet:i-signature i))
    (expect-equal nil (baphomet:i-implementations i))))

(deftest implementation-struct (:suite types :claim "MAKE-IMPLEMENTATION holds assertions, an interface and machine code")
  (let ((impl (baphomet:make-implementation :assertions '(a) :interface :i :machine-code #(1 2))))
    (expect (baphomet:implementation-p impl))
    (expect-equal '(a) (baphomet:implementation-assertions impl))
    (expect-equal :i (baphomet:implementation-interface impl))
    (expect (equalp #(1 2) (baphomet:implementation-machine-code impl)))))
