;;;; -*- Mode: LISP; Syntax: COMMON-LISP; Package: BAPHOMET/TEST; Base: 10 -*- file: test/packages-tests.lisp
;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet/test)

(defun type-packages ()
  "The packages whose names start with COMMON-LISP/."
  (remove-if-not (lambda (package)
                   (let ((name (package-name package)))
                     (and (> (length name) 12) (string= "COMMON-LISP/" name :end2 12))))
                 (list-all-packages)))

(defun definedp (symbol)
  "True if SYMBOL names a function, macro, class, variable, SETF function or type."
  (or (fboundp symbol)
      (find-class symbol nil)
      (boundp symbol)
      (fboundp `(setf ,symbol))
      (handler-case (progn (typep nil symbol) t)
        (error () nil))))

(defun cl-external-p (symbol)
  "True if SYMBOL is an external symbol of COMMON-LISP."
  (multiple-value-bind (cl status) (find-symbol (symbol-name symbol) :common-lisp)
    (and (eq cl symbol) (eq status :external))))

(defun external-symbols (package)
  (let ((symbols '()))
    (do-external-symbols (symbol package symbols)
      (push symbol symbols))))

(deftest def-exports (:suite packages :claim "DEF exports DEFINER (BAPHOMET's, which names the class too), FEXPR and PRINT-OBJECT-METHOD, and the DEF macros DEF:DEFINER exports")
  (let ((own '("DEFINER" "FEXPR" "PRINT-OBJECT-METHOD")))
    (dolist (name own)
      (expect (externalp (find-symbol name :def)) name))
    (dolist (symbol (external-symbols :def))
      (expect (or (member (symbol-name symbol) own :test #'string=)
                  (macro-function symbol))
              (symbol-name symbol))
      (expect (or (eq symbol 'baphomet:definer) (eq (symbol-package symbol) (find-package :def)))
              (symbol-name symbol)))
    (expect (eq 'def:definer 'baphomet:definer))))

(deftest exports-are-defined (:suite packages :claim "Every symbol BAPHOMET, DEF and the type-packages export names something")
  (dolist (package (list* :baphomet :def (type-packages)))
    (dolist (symbol (external-symbols package))
      ;; CL's own symbols are CL's to define; CLISP's CALL-NEXT-METHOD, for
      ;; one, has its home in CLOS and is defined only inside methods.
      (unless (cl-external-p symbol)
        (expect (definedp symbol)
                (format nil "~a:~a" (package-name (find-package package)) (symbol-name symbol)))))))

(deftest type-packages (:suite packages :claim "The 57 type-packages exist and re-export CL's own symbols")
  (expect-equal 57 (length (type-packages)))
  (dolist (package (type-packages))
    (dolist (symbol (external-symbols package))
      ;; Only CL's external symbols: ABCL's CL package has internal ones,
      ;; such as NEW, that share a name with a type-package's own.
      (multiple-value-bind (cl status) (find-symbol (symbol-name symbol) :common-lisp)
        (when (eq status :external)
          (expect (eq cl symbol) (format nil "~a:~a" (package-name package) (symbol-name symbol)))))))
  (expect (eq 'cl:block (find-symbol "BLOCK" "SPECIAL-OPERATOR")))
  (expect (externalp (find-symbol "LIST" "CL/LIST"))))

(deftest generic-interface (:suite packages :claim "Type-packages re-export the generic interface's own generic functions")
  (let ((interface (external-symbols "COMMON-LISP/GENERIC-INTERFACE")))
    (expect-equal 7 (length interface))
    (dolist (package (type-packages))
      (when (member (find-package "COMMON-LISP/GENERIC-INTERFACE") (package-use-list package))
        (dolist (symbol interface)
          (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
            (expect (and (eq found symbol) (eq status :external))
                    (format nil "~a:~a" (package-name package) (symbol-name symbol)))))))
    (expect (eq (find-symbol "COPY" "CL/FLOAT") (find-symbol "COPY" "GENERIC-INTERFACE")))
    (expect (typep (fdefinition (find-symbol "NEW" "CL/CLASS")) 'generic-function))))
