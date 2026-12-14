;; Copyright (c) 2008-2026, the BAPHOMET Authors
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet)

(defmacro when-let ((var test) &body body)
  `(let ((,var ,test))
     (when ,var ,@body)))

(defun ensure-function (form)
  (cond ((and (consp form) (member (car form) '(function quote))) (second form))
        ((or (atom form) (and (consp form) (eql (car form) 'lambda))) form)
        (t (error "Invalid ENSURE-FUNCTION input: ~A" form))))

;;; Copied from lists.lisp of alexandria project. (See
;;; http://common-lisp.net/project/alexandria/)
(defun ensure-list (form)
  "If FORM is a list, it is returned. Otherwise returns the list designated by
FORM."
  (if (listp form)
      form
      (list form)))

;;; ENSURE-PLIST

(defun ensure-plist (form)
  "If FORM is of type PROPERTY-LIST, return it. Otherwise, attempt to
   coerce FORM to an object of type PROPERTY-LIST or fail miserably."
    (typecase form
      (null nil)
      (property-list form)
      (association-list (alist-plist form))
      (hash-table (hash-table-plist form))
      (proper-list (ensure-plist (append (car form) (ensure-plist (cdr form)))))
      (otherwise (error "The ~A parameter value cannot be coerced to a PLIST" (type-of form)))))

(defun assoc-val (item alist)
  (let ((val (assoc item alist)))
    (typecase val
      (null nil)
      (cons (or (cdr val) :no-value))
      (otherwise (error "~S is not an association list." val)))))

(defun assoc-val-if (predicate alist &key key)
  (when (funcall predicate)
    (assoc-val key alist)))

(defun assoc-val-if-not (predicate alist &key key)
  (unless (funcall predicate)
    (assoc-val key alist)))

;;; Copied from cl-ppcre project of Dr. Edmund Weitz. Reference implementation
;;; posted to comp.lang.lisp as <cy3bshuf30f.fsf@ljosa.com> by Vebjorn Ljosa.
#-lispworks
(defmacro with-unique-names ((&rest bindings) &body body)
  "Syntax: WITH-UNIQUE-NAMES ( { var | (var x) }* ) declaration* form*

Executes a series of forms with each VAR bound to a fresh,
uninterned symbol. The uninterned symbol is as if returned by a call
to GENSYM with the string denoted by X - or, if X is not supplied, the
string denoted by VAR - as argument.

The variable bindings created are lexical unless special declarations
are specified. The scopes of the name bindings and declarations do not
include the Xs.

The forms are evaluated in order, and the values of all but the last
are discarded \(that is, the body is an implicit PROGN)."
  `(let ,(mapcar #'(lambda (binding)
                     (check-type binding (or cons symbol))
                     (if (consp binding)
                       (destructuring-bind (var x) binding
                         (check-type var symbol)
                         `(,var (gensym ,(etypecase x
                                          (symbol (symbol-name x))
                                          (character (string x))
                                          (string x)))))
                       `(,binding (gensym ,(symbol-name binding)))))
                 bindings)
         ,@body))

(defun parse-components (body)
  "Parses supplied BODY with respect to ([[declaration* | documentation]] form*)
pattern and returns list of DECLARATIONS, DOCUMENTATION and FORM values."
  ;; Not LOOP's FOR ... ON with FORMS read in FINALLY: the value of an
  ;; iteration variable after the loop ends is up to the implementation, and
  ;; Clasp leaves the last cons there when BODY is all declarations.
  (let ((declarations '())
        (documentation nil)
        (forms body))
    (loop while forms
          do (let ((form (car forms)))
               (cond ((and (listp form)
                           (eql (car form) 'declare))
                      (push form declarations))
                     ((and (stringp form)
                           (null documentation)
                           (cdr forms))
                      (setq documentation form))
                     (t (return))))
             (setq forms (cdr forms)))
    (list (nreverse declarations) documentation forms)))

(defmacro with-components ((declarations docstring rest) target-body &body body)
  "Binds passed DECLARATIONS, DOCSTRING and REST to the related parts of the
TARGET-BODY."
  `(destructuring-bind (,declarations ,docstring ,rest)
       (parse-components ,target-body)
     ,@body))

;; rename to def:print-object
(defmacro def:print-object-method ((class &key (identity t) (type t) package)
                                   (self &optional stream) &body body)
  "Define a PRINT-OBJECT method using PRINT-UNREADABLE-OBJECT."
  (let ((stream-symbol (or stream (gensym))))
    (with-components (declarations docstring body) body
      `(defmethod print-object ((,self ,class) ,stream-symbol)
         ,@declarations
         ,@(when docstring (list docstring))
         (print-unreadable-object
             (,self ,stream-symbol :type ,type :identity ,identity)
           (let (,@(unless stream `((*standard-output* ,stream-symbol)))
                 ,@(when package `((*package* (find-package ',package)))))
             ,@body))))))

;;; FEXPRs
;;;
;;; A Maclisp FEXPR gets its arguments unevaluated, as one list, and may
;;; take a second parameter: the environment of the call, which it can pass
;;; to EVAL. Common Lisp's EVAL takes no environment, and a caller's lexical
;;; variables don't exist apart from its compiled code. So the environment
;;; here is what the call site can capture when DEF:FEXPR's macro expands:
;;; a reader and a writer for each lexical variable that the argument forms
;;; name. FEXPR-EVAL evaluates a form with those variables in scope. The
;;; lexical variables of an environment are found with the CLtL2 function
;;; VARIABLE-INFORMATION, where the implementation has one.

(defstruct (fexpr-environment (:constructor make-fexpr-environment (variables)))
  "The lexical variables a FEXPR call captured, as (NAME READER WRITER)."
  (variables '() :type list :read-only t))

(defun %lexical-variable-p (symbol environment)
  "True if SYMBOL names a lexical variable in the macro ENVIRONMENT. False
where the implementation has no CLtL2 VARIABLE-INFORMATION. Outside SBCL
it is looked up by name, in LispWorks' HCL or in CCL, so that a missing
one can't stop BAPHOMET from loading."
  (declare (ignorable symbol environment))
  #+sbcl (eq (sb-cltl2:variable-information symbol environment) :lexical)
  #-sbcl
  (let ((lookup (some (lambda (package)
                        (and (find-package package)
                             (find-symbol "VARIABLE-INFORMATION" package)))
                      '("HCL" "CCL"))))
    (and lookup (fboundp lookup)
         (eq (funcall lookup symbol environment) :lexical))))

(defun %form-symbols (tree)
  "The symbols in TREE, once each, leaving out NIL, keywords and constants."
  (let ((seen '()))
    (labels ((walk (x)
               (cond ((consp x) (walk (car x)) (walk (cdr x)))
                     ((and x (symbolp x) (not (keywordp x)) (not (constantp x)))
                      (pushnew x seen)))))
      (walk tree))
    (nreverse seen)))

(defun %capture-lexicals (forms environment)
  "A form that makes a FEXPR-ENVIRONMENT holding a reader and a writer for
each lexical variable of ENVIRONMENT that FORMS name."
  `(make-fexpr-environment
    (list ,@(loop for name in (%form-symbols forms)
                  when (%lexical-variable-p name environment)
                    collect (let ((value (gensym "VALUE")))
                              `(list ',name
                                     (lambda () ,name)
                                     (lambda (,value) (setq ,name ,value))))))))

(defun fexpr-variable (reader writer)
  (declare (ignore writer))
  (funcall reader))

(defun (setf fexpr-variable) (value reader writer)
  (declare (ignore reader))
  (funcall writer value))

(defun fexpr-eval (form &optional environment)
  "Evaluate FORM as EVAL does, with the lexical variables that ENVIRONMENT,
a FEXPR's second parameter, captured in scope: FORM can read them and set
them. Without ENVIRONMENT, the same as EVAL."
  (let ((variables (and environment (fexpr-environment-variables environment))))
    (if variables
        (eval `(symbol-macrolet
                   ,(loop for (name reader writer) in variables
                          collect `(,name (fexpr-variable ,reader ,writer)))
                 ,form))
        (eval form))))

;; Liberated from SHRDLU (the Common Lisp version in the Arcanum Collection)
(defmacro def:fexpr (fexpr-name (fexpr-arg &optional (env-arg nil env-p)) &body fexpr-body)
  "Improved (*i.e.*, working) way to implement the defun-fexpr. With
ENV-ARG, the call's environment is passed too, for FEXPR-EVAL."
  (let ((subr-name (intern (concatenate 'string "APPLY-" (symbol-name fexpr-name)))))
    (if env-p
        (let ((whole (gensym "ARGUMENTS"))
              (environment (gensym "ENVIRONMENT")))
          `(progn (defmacro ,fexpr-name (&rest ,whole &environment ,environment)
                    (list ',subr-name
                          (list 'quote ,whole)
                          (%capture-lexicals ,whole ,environment)))
                  (defun ,subr-name (,fexpr-arg &optional ,env-arg)
                    ,@fexpr-body)
                  ',fexpr-name))
        `(progn (defmacro ,fexpr-name (&rest ,fexpr-arg)
                 `(,',subr-name ',,fexpr-arg))
                (defun ,subr-name (,fexpr-arg)
                  ,@fexpr-body)
                ',fexpr-name))))
