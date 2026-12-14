;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet)

#-lispworks
(defparameter *user-package* :cl-user)

(defparameter *language* :common-lisp
  "The language whose types DEF:DEFINER makes type-packages for. Its name
begins the type-package's \"<LANGUAGE>.TYPES.<NAME>\" nickname.")

;;; ABSTRACT DEFINER DECLARATIONS

(defclass definer-class (funcallable-standard-class)
  ((name :initarg :definer-name :initform nil :accessor definer-name-of)
   (options :initarg :definer-options :initform nil :accessor definer-options-of)
   (signature :initarg :definer-signature :initform nil :accessor definer-signature-of)
   (expansion-env :initarg :definer-expansion-env :initform nil :accessor definer-expansion-env-of)
   (call-form :initarg :definer-call-form :initform nil :accessor definer-call-form-of)
   (forms :initarg :definer-forms :initform nil :accessor definer-forms-of))
  (:documentation "Generic class holding definer meta information."))

(defmethod validate-superclass ((class definer-class) (superclass funcallable-standard-class))
  t)

;; FUNCALLABLE-STANDARD-OBJECT is itself a STANDARD-CLASS on some
;; implementations (ECL), so a definer class must accept a standard class
;; as a superclass too.  This has to be in place before DEFINER below.
(defmethod validate-superclass ((class definer-class) (superclass standard-class))
  t)

(defclass definer (funcallable-standard-object)
  ((name :initarg :name :initform nil :accessor name-of)
   (options :initarg :options :initform nil :accessor options-of)
   (signature :initarg :signature :initform nil :accessor signature-of)
   (expansion-env :initarg :expansion-env :initform nil :accessor expansion-env-of)
   (call-form :initarg :call-form :initform nil :accessor call-form-of)
   (forms :initarg :forms :initform nil :accessor forms-of))
  (:metaclass definer-class))

(def:print-object-method (definer :identity nil) (self stream)
  (format stream "definer ~s" (name-of self)))

(defun get-definer (name &optional (package *package*))
  "Returns the definer class named \"<NAME>-DEFINER\", looked up first in
PACKAGE and then in BAPHOMET. Signals an error if there is none. Never
interns a symbol."
  (let ((class-name (format nil "~:@(~a-definer~)" name)))
    (or (loop for pkg in (list package :baphomet)
              for symbol = (and (find-package pkg) (find-symbol class-name pkg))
              for class = (and symbol (find-class symbol nil))
              when class return class)
        (error "Unknown definer: `~a'." name))))

(defgeneric available-definer-options (definer)
  (:documentation "List of available options for related definer.")
  (:method ((definer definer))
    nil))

(defgeneric restricted-definer-options (definer)
  (:documentation
   "List of restricted option combinations for related definer.")
  (:method ((definer definer))
    nil))

(defgeneric initialize-definer (definer)
  (:documentation "Initializes related definer class slots."))

(defmethod initialize-definer ((self definer))
  self)

(defgeneric expand-definer (definer)
  (:documentation "Expands related definer class into its compilation form."))

(defmethod expand-definer ((self definer))
  self)

;;; COMMON ROUTINES

(defun definer-type (definer)
  (class-name (class-of definer)))

(defclass keyword-definer (definer) ()
  (:metaclass definer-class))

;;; DEFINER MACRO

(defun %definer-clause (key body)
  "The forms of the (KEY form*) clause in BODY, and whether there is one."
  (let ((clause (find key body :key (lambda (form) (and (consp form) (car form))))))
    (values (rest clause) (and clause t))))

(defun %definer-option-characters (definer-options)
  "DEFINER-OPTIONS as a list of characters: a list of characters, or a string
or symbol whose name's characters are the options."
  (etypecase definer-options
    (list (dolist (option definer-options definer-options)
            (unless (characterp option)
              (error "Definer option ~s is not a character." option))))
    ((or string symbol) (coerce (string definer-options) 'list))))

(in-package :def)

(defmacro def:definer (&whole whole type-name definer-options
                       (&optional eval-type-op instance-name typed-lambda-list return-type)
                       &body body)
  "Define a new kind of definition form: a type-package named TYPE-NAME, a
definer class <TYPE-NAME>-DEFINER, and a macro DEF:<TYPE-NAME> that expands a
definition by initializing and expanding an instance of that class.

DEFINER-OPTIONS lists the option characters that DEF:<TYPE-NAME> accepts;
with #\\e among them, DEF:<TYPE-NAME> is exported from DEF. The signature
(EVAL-TYPE-OP INSTANCE-NAME TYPED-LAMBDA-LIST RETURN-TYPE) is kept on the
class. BODY holds an (:INITIALIZER form*) and an (:EXPANDER form*) clause;
their forms run with the variable DEFINER, read in the current package,
bound to the definer instance. The expander's last value is the expansion."
  (check-type type-name (and symbol (not null)))
  (let* ((name (symbol-name type-name))
         (options (baphomet::%definer-option-characters definer-options))
         (macro (multiple-value-bind (symbol status) (find-symbol name :def)
                  (when (and symbol (not (eq (symbol-package symbol) (find-package :def))))
                    (error "DEF:DEFINER can't define ~s: DEF already has the ~(~a~) symbol ~s."
                           type-name status symbol))
                  (intern name :def)))
         (class (intern (format nil "~A-DEFINER" name) *package*))
         (variable (intern "DEFINER" *package*))
         (language (string baphomet::*language*))
         (signature (baphomet:signature eval-type-op instance-name typed-lambda-list return-type)))
    (multiple-value-bind (initializer initializer-p) (baphomet::%definer-clause :initializer body)
      (multiple-value-bind (expander expander-p) (baphomet::%definer-clause :expander body)
        `(eval-when (:compile-toplevel :load-toplevel :execute)
           (defpackage ,name
             (:nicknames ,(format nil "~A.TYPES.~A" language name)
                         ,(format nil "CL.TYPE.~A" name))
             (:use "COMMON-LISP" "BAPHOMET"))
           (defclass ,class (baphomet:definer) ()
             (:metaclass baphomet:definer-class))
           (let ((class (find-class ',class)))
             (setf (baphomet:definer-name-of class) ',type-name
                   (baphomet:definer-options-of class) ',options
                   (baphomet:definer-signature-of class) ',signature
                   (baphomet:definer-expansion-env-of class) nil
                   (baphomet:definer-call-form-of class) ',whole
                   (baphomet:definer-forms-of class) ',body))
           (defmethod baphomet:available-definer-options ((,variable ,class))
             ',options)
           (defmethod baphomet:initialize-definer ((,variable ,class))
             ,@(if initializer-p
                   initializer
                   `((baphomet:validate-definer-options ,variable)))
             ,variable)
           (defmethod baphomet:expand-definer ((,variable ,class))
             ,@(if expander-p
                   expander
                   `((error "Definer ~s has no :EXPANDER clause." ',type-name))))
           (defmacro ,macro (&whole whole &environment environment (&rest options) signature &body body)
             (baphomet:expand-definer
              (baphomet:initialize-definer
               (make-instance ',class
                              :name (if (listp signature) (second signature) signature)
                              :options options
                              :signature (if (listp signature)
                                             (destructuring-bind (&optional op name lambda-list return-type)
                                                 signature
                                               (baphomet:signature op name lambda-list return-type))
                                             signature)
                              :expansion-env environment
                              :call-form whole
                              :forms body))))
           ,@(when (member #\e options :test #'char-equal)
               `((export ',macro :def)))
           ',macro)))))
