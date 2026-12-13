;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: BAPHOMET/TEST; Base: 10 -*- file: test/utilities-tests.lisp
;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet/test)

(defun alists ()
  "A generator of association lists with distinct keyword keys."
  (make-generator
   (lambda (prng)
     (let ((keys (remove-duplicates (draw (list-of (keywords) :max-length 6) prng))))
       (mapcar (lambda (k) (cons k (draw (integers 0 99) prng))) keys)))
   "alists with distinct keyword keys"))

(deftest alist-plist-round-trip (:suite utilities :trials 200 :claim "PLIST-ALIST undoes ALIST-PLIST, keeping order")
  (with-factors ((alist (alists)))
    (let ((plist (baphomet::alist-plist alist)))
      (expect-equal (* 2 (length alist)) (length plist))
      (expect-equal alist (baphomet::plist-alist plist)))))

(deftest hash-table-conversions (:suite utilities :trials 100 :claim "HASH-TABLE-ALIST and -PLIST hold every entry once")
  (with-factors ((alist (alists)))
    (let ((table (make-hash-table)))
      (loop for (k . v) in alist do (setf (gethash k table) v))
      (let ((out (baphomet::hash-table-alist table)))
        (expect-equal (length alist) (length out))
        (expect (every (lambda (pair) (member pair out :test #'equal)) alist)))
      (let ((out (baphomet::hash-table-plist table)))
        (expect-equal (* 2 (length alist)) (length out))
        (expect (every (lambda (pair) (eql (cdr pair) (getf out (car pair)))) alist))))))

(deftest ensure-plist (:suite utilities :trials 100 :claim "ENSURE-PLIST gives the same plist from a plist, an alist or a hash table")
  (with-factors ((alist (alists)))
    (let ((plist (baphomet::alist-plist alist))
          (table (make-hash-table)))
      (loop for (k . v) in alist do (setf (gethash k table) v))
      (expect-equal plist (baphomet:ensure-plist plist))
      (expect-equal plist (baphomet:ensure-plist alist))
      (let ((from-table (baphomet:ensure-plist table)))
        (expect (every (lambda (pair) (eql (cdr pair) (getf from-table (car pair)))) alist))))))

(deftest ensure-plist-errors (:suite utilities :claim "ENSURE-PLIST returns NIL for NIL and signals an error for what it can't coerce")
  (expect-equal nil (baphomet:ensure-plist nil))
  (expect-signals error (baphomet:ensure-plist 42)))

(deftest ensure-list (:suite utilities :trials 50 :claim "ENSURE-LIST returns a list unchanged and wraps anything else")
  (with-factors ((x (one-of '(nil (1 2) 3 :a "s"))))
    (if (listp x)
        (expect (eq x (baphomet:ensure-list x)))
        (expect-equal (list x) (baphomet:ensure-list x)))))

(deftest ensure-symbol (:suite utilities :claim "ENSURE-SYMBOL interns a designated name in a package")
  (expect-equal '(cons :external) (multiple-value-list (baphomet:ensure-symbol :cons :cl)))
  (expect (eq (scratch-symbol "ENSURED") (baphomet:ensure-symbol "ENSURED" :baphomet/test-scratch))))

(deftest ensure-function (:suite utilities :claim "ENSURE-FUNCTION strips FUNCTION and QUOTE and keeps names and lambdas")
  (expect-equal 'car (baphomet:ensure-function '#'car))
  (expect-equal 'car (baphomet:ensure-function ''car))
  (expect-equal 'car (baphomet:ensure-function 'car))
  (expect-equal '(lambda (x) x) (baphomet:ensure-function '(lambda (x) x)))
  (expect-signals error (baphomet:ensure-function '(car x))))

(deftest assoc-val (:suite utilities :claim "ASSOC-VAL gives the datum, :NO-VALUE for a NIL datum and NIL for a missing key")
  (expect-equal 1 (baphomet:assoc-val :a '((:a . 1))))
  (expect-equal :no-value (baphomet:assoc-val :a '((:a))))
  (expect-equal nil (baphomet:assoc-val :b '((:a . 1))))
  (expect-equal 1 (baphomet:assoc-val-if (constantly t) '((:a . 1)) :key :a))
  (expect-equal nil (baphomet:assoc-val-if (constantly nil) '((:a . 1)) :key :a))
  (expect-equal 1 (baphomet:assoc-val-if-not (constantly nil) '((:a . 1)) :key :a))
  (expect-equal nil (baphomet:assoc-val-if-not (constantly t) '((:a . 1)) :key :a)))

(deftest when-let (:suite utilities :claim "WHEN-LET runs its body only when the bound value is true")
  (expect-equal 2 (baphomet:when-let (x 1) (1+ x)))
  (expect-equal nil (baphomet:when-let (x nil) (error "not reached ~a" x))))

(deftest with-unique-names (:suite utilities :claim "WITH-UNIQUE-NAMES binds fresh uninterned symbols")
  (baphomet:with-unique-names (a (b "BEE"))
    (expect (null (symbol-package a)))
    (expect (not (eq a b)))
    (expect (eql 0 (search "BEE" (symbol-name b))))))

(defun bodies ()
  "A generator of bodies: declarations, an optional docstring, then forms."
  (make-generator
   (lambda (prng)
     (let ((decls (loop repeat (draw (integers 0 2) prng) collect '(declare (ignorable x))))
           (doc (and (draw (booleans) prng) (list "doc")))
           (forms (loop repeat (draw (integers 0 3) prng) collect '(f x))))
       (list decls doc forms)))
   "declarations, docstring and forms"))

(deftest parse-components (:suite utilities :trials 200 :claim "PARSE-COMPONENTS splits a body into declarations, docstring and forms")
  (with-factors ((parts (bodies)))
    (destructuring-bind (decls doc forms) parts
      (let ((body (append decls doc forms)))
        (destructuring-bind (d s f) (baphomet:parse-components body)
          (expect-equal decls d)
          (if (and doc forms)
              (progn (expect-equal "doc" s) (expect-equal forms f))
              ;; A docstring with nothing after it is the body's value.
              (progn (expect-equal nil s) (expect-equal (append doc forms) f))))
        (baphomet:with-components (d s f) body
          (expect-equal decls d)
          (expect (or (null s) (stringp s)))
          (expect (listp f)))))))
