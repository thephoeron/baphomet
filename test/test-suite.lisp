;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: BAPHOMET/TEST; Base: 10 -*- file: test/test-suite.lisp
;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet/test)

;;; The cl-falsify suites for BAPHOMET. Run them with
;;; (asdf:test-system :baphomet), or (cl-falsify:run 'baphomet/test:all).

(defsuite all :documentation "Every test of BAPHOMET.")
(defsuite types :parent all :documentation "Derived types, structures and evaluation operators.")
(defsuite utilities :parent all :documentation "List, plist and body utilities.")
(defsuite definers :parent all :documentation "The definer protocol and its options.")
(defsuite definition-forms :parent all :documentation "The built-in definer classes.")
(defsuite def :parent all :documentation "The DEF package: DEFINER, FEXPR, PRINT-OBJECT-METHOD.")
(defsuite parsers :parent all :documentation "The internal parser-rule registry.")
(defsuite packages :parent all :documentation "The type-packages and the packages' exports.")

(defun scratch-symbol (name)
  "NAME interned in the scratch package."
  (intern (string name) :baphomet/test-scratch))

(defun evaluate (form)
  "Evaluate FORM with *PACKAGE* the scratch package."
  (let ((*package* (find-package :baphomet/test-scratch)))
    (eval form)))

(defun read-scratch (string)
  "Read STRING in the scratch package."
  (let ((*package* (find-package :baphomet/test-scratch)))
    (read-from-string string)))

(defun expand (class options forms)
  "The expansion of a definer of CLASS with OPTIONS and FORMS, made in the
scratch package."
  (let ((*package* (find-package :baphomet/test-scratch)))
    (baphomet:expand-definer
     (baphomet:initialize-definer
      (make-instance class :options options :forms forms)))))

(defun define (class options forms)
  "Expand a definer of CLASS and evaluate the expansion, in the scratch
package."
  (evaluate (expand class options forms)))

(defun externalp (symbol)
  "True if SYMBOL is external in its home package."
  (eq :external (nth-value 1 (find-symbol (symbol-name symbol) (symbol-package symbol)))))

(defvar *counter* 0)

(defun fresh-name (prefix)
  "A new symbol in the scratch package, so that repeated trials don't
redefine one another's definitions."
  (scratch-symbol (format nil "~:@(~a~)-~d" prefix (incf *counter*))))

(defun keywords ()
  "A generator of a few keywords."
  (one-of '(:a :b :c :d :e :f :g :h)))
