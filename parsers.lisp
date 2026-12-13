;; Copyright (c) 2022, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;; Released under the MIT License. See baphomet/LICENSE for more information.

(in-package :baphomet)

;;; A registry of parser rules, kept by parser context. Internal: nothing
;;; here is exported, and the module doesn't follow BAPHOMET definer syntax
;;; yet. A rule is the list (NAME PATTERN . BODY), kept as data; nothing
;;; here matches or runs it.

(defvar *parsers* (make-hash-table :test 'eq)
  "The rules of every parser context: a hash table from a context keyword to
its list of rules, in the order they were defined.")

(defvar *current-parser-context* :default
  "The keyword of the parser context that DEFRULE adds rules to.")

(defun keywordize (name)
  "The keyword whose name is the string NAME designates."
  (intern (string name) :keyword))

(defun parser-rules (&optional (context *current-parser-context*))
  "The rules of parser CONTEXT, in the order they were defined, and whether
CONTEXT is known."
  (gethash (keywordize context) *parsers*))

(defun find-rule (name &optional (context *current-parser-context*))
  "The rule named NAME in parser CONTEXT, or NIL."
  (find name (parser-rules context) :key #'first))

(defun add-rule (name pattern body &optional (context *current-parser-context*))
  "Add the rule (NAME PATTERN . BODY) to parser CONTEXT, replacing any rule
of the same NAME there in place. Returns NAME."
  (let* ((context (keywordize context))
         (rule (list* name pattern body))
         (rules (gethash context *parsers*))
         (old (position name rules :key #'first)))
    (if old
        (setf (nth old rules) rule)
        (setf (gethash context *parsers*) (append rules (list rule))))
    name))

(defun clear-parser-context (&optional (context *current-parser-context*))
  "Remove parser CONTEXT and all its rules. Returns true if it was known."
  (remhash (keywordize context) *parsers*))

(defmacro in-parser-context (name)
  "Make NAME, as a keyword, the parser context that later DEFRULE forms add
to, at compile time as well as at load time."
  (let ((name-key (keywordize name)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setf *current-parser-context* ,name-key)
       (multiple-value-bind (rules knownp) (gethash ,name-key *parsers*)
         (declare (ignore rules))
         (unless knownp
           (setf (gethash ,name-key *parsers*) '())))
       ,name-key)))

(defmacro defrule (name pattern &body body)
  "Add the rule (NAME PATTERN . BODY), unevaluated, to the current parser
context, replacing any rule named NAME there. Returns NAME."
  `(add-rule ',name ',pattern ',body))
