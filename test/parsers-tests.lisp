;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: BAPHOMET/TEST; Base: 10 -*- file: test/parsers-tests.lisp
;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet/test)

;;; The parser-rule registry is internal to BAPHOMET. Each test works in a
;;; context of its own, with *CURRENT-PARSER-CONTEXT* bound around it.

(defmacro with-parser-context ((var prefix) &body body)
  `(let* ((,var (baphomet::keywordize (fresh-name ,prefix)))
          (baphomet::*current-parser-context* baphomet::*current-parser-context*))
     (unwind-protect (progn ,@body)
       (baphomet::clear-parser-context ,var))))

(deftest keywordize (:suite parsers :trials 20 :claim "KEYWORDIZE interns the name a string designator gives in KEYWORD")
  (with-factors ((name (string-of :alphabet "ABCXYZ-" :min-length 1 :max-length 8)))
    (expect-equal (intern name :keyword) (baphomet::keywordize name))
    (expect-equal (intern name :keyword) (baphomet::keywordize (make-symbol name)))))

(deftest in-parser-context (:suite parsers :claim "IN-PARSER-CONTEXT makes a context current and known")
  (with-parser-context (context "ctx")
    (expect-equal context (eval `(baphomet::in-parser-context ,context)))
    (expect-equal context baphomet::*current-parser-context*)
    (expect-equal '(nil t) (multiple-value-list (baphomet::parser-rules context)))
    (eval `(baphomet::in-parser-context ,context))
    (expect-equal '(nil t) (multiple-value-list (baphomet::parser-rules context))
                  :description "entering a known context keeps its rules")))

(deftest defrule (:suite parsers :trials 10 :claim "DEFRULE keeps rules in definition order, replacing a rule of the same name in place")
  (with-parser-context (context "ctx")
    (eval `(baphomet::in-parser-context ,context))
    (with-factors ((names (list-of (keywords) :min-length 1 :max-length 12)))
      (let ((expected '()))
        (loop for name in names
              for i from 0
              do (expect-equal name (eval `(baphomet::defrule ,name (,i) (list ,i))))
                 (let ((old (assoc name expected)))
                   (if old
                       (setf (second old) (list i) (cddr old) `((list ,i)))
                       (setf expected (append expected (list (list name (list i) `(list ,i))))))))
        (expect-equal expected (baphomet::parser-rules))
        (dolist (rule expected)
          (expect-equal rule (baphomet::find-rule (first rule) context)))
        (expect-equal nil (baphomet::find-rule :no-such-rule context))))))

(deftest clear-parser-context (:suite parsers :claim "CLEAR-PARSER-CONTEXT forgets a context and its rules")
  (with-parser-context (context "ctx")
    (baphomet::add-rule 'r '(a) '(1) context)
    (expect (baphomet::clear-parser-context context))
    (expect-equal '(nil nil) (multiple-value-list (baphomet::parser-rules context)))
    (expect (not (baphomet::clear-parser-context context)))))
