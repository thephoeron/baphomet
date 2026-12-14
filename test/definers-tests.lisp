;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: BAPHOMET/TEST; Base: 10 -*- file: test/definers-tests.lisp
;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet/test)

(deftest definer-instances (:suite definers :claim "A definer is a funcallable instance whose slots default to NIL")
  (let ((d (make-instance 'baphomet:function-definer :name 'foo :options '(:e) :forms '(foo () 1))))
    ;; Not FUNCTIONP: on ECL a funcallable instance is a function only once
    ;; its funcallable-instance function is set, and a definer's never is.
    (expect (typep d 'closer-mop:funcallable-standard-object))
    (expect (typep d 'baphomet:definer))
    (expect-equal 'foo (baphomet:name-of d))
    (expect-equal '(:e) (baphomet:options-of d))
    (expect-equal '(foo () 1) (baphomet:forms-of d))
    (expect-equal nil (baphomet:signature-of d))
    (expect-equal 'baphomet:function-definer (baphomet:definer-type d))
    (expect-equal "#<FUNCTION-DEFINER definer BAPHOMET/TEST::FOO>"
                  (let ((*package* (find-package :baphomet))) (prin1-to-string d))
                  :test #'string-equal)))

(deftest definer-class-slots (:suite definers :claim "A definer class's meta information defaults to NIL and can be set")
  (let ((class (find-class 'baphomet:function-definer)))
    (expect (typep class 'baphomet:definer-class))
    (expect-equal nil (baphomet:definer-call-form-of class))))

(deftest get-definer (:suite definers :claim "GET-DEFINER finds built-in and current-package definer classes, and interns nothing")
  (expect (eq (find-class 'baphomet:function-definer) (baphomet:get-definer "function")))
  (expect (eq (find-class 'baphomet:class-definer) (baphomet:get-definer :class)))
  (expect-signals error (baphomet:get-definer "no-such-thing"))
  (expect (null (find-symbol "NO-SUCH-THING-DEFINER" *package*)))
  (expect (null (find-symbol "NO-SUCH-THING-DEFINER" :baphomet))))

(deftest protocol-defaults (:suite definers :claim "The base definer has no options, and initializes and expands to itself")
  (let ((d (make-instance 'baphomet:keyword-definer)))
    (expect-equal nil (baphomet:available-definer-options d))
    (expect-equal nil (baphomet:restricted-definer-options d))
    (expect (eq d (baphomet:initialize-definer d)))
    (expect (eq d (baphomet:expand-definer d)))))

(defun options-of-after (class options)
  (let ((d (make-instance class :options options :forms '(foo (x) x))))
    (baphomet:initialize-definer d)
    (baphomet:options-of d)))

(deftest option-letters (:suite definers :claim "A symbol of option letters is split into characters")
  (expect-equal '(#\I #\E) (options-of-after 'baphomet:function-definer '(:ie)))
  (expect-equal '() (options-of-after 'baphomet:function-definer '()))
  (expect (baphomet:has-option-p (make-instance 'baphomet:function-definer :options '(#\i)) #\I)))

(deftest option-errors (:suite definers :claim "Unknown, extra and restricted options signal errors")
  (expect-signals error (options-of-after 'baphomet:function-definer '(:x)))
  (expect-signals error (options-of-after 'baphomet:function-definer '(:e :documentation "d")))
  (expect-signals error (options-of-after 'baphomet:function-definer '(:od))))

(deftest extra-options-after-nil (:suite definers :claim "NIL in place of option letters leaves only extra options")
  (let ((d (make-instance 'baphomet:print-object-definer
                          :options '(nil :print-type nil) :forms '(point (self stream) 1))))
    (baphomet:initialize-definer d)
    (expect-equal '() (baphomet:options-of d))
    (expect-equal nil (baphomet::print-type-of d))))

(deftest option-validators (:suite definers :claim "The option validators accept their type and reject others")
  (let ((d (make-instance 'baphomet:function-definer :name 'foo)))
    (expect-equal t (baphomet:ensure-boolean-option d :x t))
    (expect-signals error (baphomet:ensure-boolean-option d :x 1))
    (expect-equal "s" (baphomet:ensure-string-option d :x "s"))
    (expect-signals error (baphomet:ensure-string-option d :x 's))
    (expect-equal '#'car (baphomet:ensure-function-option d :x '#'car))
    (expect-equal '(fdefinition car) (baphomet:ensure-function-option d :x 'car))
    (expect-signals error (baphomet:oerror "~s ~s ~s" :opts d))))

(deftest combine-option-writers (:suite definers :claim "COMBINE-OPTION-WRITERS applies each writer, leaves the caller's list alone, and rejects unknown keys")
  (let* ((d (make-instance 'baphomet:constant-definer :name 'k))
         (writer (baphomet:combine-option-writers
                  (list :documentation (baphomet:make-option-writer baphomet::documentation-of
                                                                    baphomet:ensure-string-option))))
         (options (list :documentation "doc")))
    (funcall writer d options)
    (expect-equal "doc" (baphomet::documentation-of d))
    (expect-equal '(:documentation "doc") options)
    (expect-signals error (funcall writer d (list :nope 1)))))
