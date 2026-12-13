# DEF

The `def` package (nickname `define`) holds the definition forms:
`def:definer`, which makes new ones, and the two canonical forms
`def:fexpr` and `def:print-object-method`. Each definition form that
`def:definer` makes is a macro in `def`, exported when its definer has the
`e` option.

`def:definer` is the same symbol as `baphomet:definer`, which also names
the class of definers ([Definers](definers.md)).

Examples on this page run in a package that uses `common-lisp` and
`baphomet`, and write the `def:` prefix.

---

### def:definer

**Kind:** macro.

**Syntax:** `(def:definer type-name definer-options (eval-op instance-name typed-lambda-list return-type) clause*)`

**Clauses:** `(:initializer form*)`, `(:expander form*)`

Defines a new kind of definition form named TYPE-NAME, a symbol:

- a type-package named TYPE-NAME, using `common-lisp` and `baphomet`, with
  the nicknames `<LANGUAGE>.TYPES.<TYPE-NAME>` and `CL.TYPE.<TYPE-NAME>`,
  where LANGUAGE is `*language*`;
- a definer class `<TYPE-NAME>-DEFINER`, interned in the current package,
  whose class slots hold TYPE-NAME, the options, the signature, the whole
  `def:definer` form and its clauses;
- methods on `available-definer-options`, which returns DEFINER-OPTIONS,
  and on `initialize-definer` and `expand-definer`, which run the clauses'
  forms with the variable `definer`, read in the current package, bound to
  the definer instance;
- the macro `def:<type-name>`, exported from `def` when DEFINER-OPTIONS has
  `#\e`.

DEFINER-OPTIONS is a list of option characters, or a string or symbol whose
name's characters are the options. Without an `:initializer` clause, the
instance's options are checked with `validate-definer-options`. The last
value of the `:expander` clause is the expansion.

The macro is used as `(def:<type-name> options (eval-op name typed-lambda-list return-type) form*)`.
It makes an instance of the definer class with NAME, OPTIONS, a
`signature`, the macro environment, the whole call and the FORMs, and
expands to what `initialize-definer` and `expand-definer` make of it.

`def:definer` returns `def:<type-name>`.

**Signals:** a type error when TYPE-NAME isn't a non-nil symbol; an error
when `def` already has a symbol of TYPE-NAME's name from another package,
such as `list`, which it inherits from `common-lisp`; and an error from
the macro when there is no `:expander` clause.

```lisp
(def:definer widget (#\e) (=> widget (x) t)
  (:expander `(defun ,(name-of definer) ,@(forms-of definer))))
=> DEF:WIDGET
(def:widget () (=> double (x) t) (x) (* 2 x))
=> DOUBLE
(double 21)
=> 42
(package-nicknames "WIDGET")
=> ("COMMON-LISP.TYPES.WIDGET" "CL.TYPE.WIDGET")
(definer-signature-of (find-class 'widget-definer))
=> (SIGNATURE => WIDGET (X) T)
(macroexpand-1 '(def:widget (:x) (=> triple (x) t) (x) (* 3 x)))
;; signals ERROR
(macroexpand-1 '(def:definer list () ()))
;; signals ERROR
```

### def:fexpr

**Kind:** macro.

**Syntax:** `(def:fexpr name (argument [environment]) form*)`

Defines NAME as a macro that passes its arguments, unevaluated, as one
list to the function `apply-<name>`, which it also defines with FORMs as
its body and ARGUMENT bound to that list. Returns NAME. This is the
Maclisp FEXPR, `(defun name fexpr (argument) ...)`, written as a macro and
a function.

With ENVIRONMENT, each call also passes its environment, bound to
ENVIRONMENT: what [`fexpr-eval`](#fexpr-eval) needs to evaluate a form
with the caller's lexical variables in scope. `apply-<name>` takes the
environment as an optional second argument; called without one, it
evaluates in the null lexical environment, as `eval` does.

How it differs from a Maclisp FEXPR:

- **Lexical variables:** a form the body evaluates with `eval` sees only
  special variables. With ENVIRONMENT and `fexpr-eval`, it also sees the
  caller's lexical variables, but only those that the call's argument
  forms name, and not lexical functions, macros, blocks or tags. The
  variables are found with the CLtL2 function `variable-information`, on
  SBCL, LispWorks and Clozure CL; elsewhere the environment holds none.
  Only SBCL has been tested.
- **Calling it as a function:** NAME is a macro, so `funcall` and `apply`
  don't work on it. Call `apply-<name>` with the list instead.
- **Changing the arguments:** the argument list is a quoted constant, so
  the body mustn't change it destructively.
- **The helper's package:** `apply-<name>` is interned in the current
  package, not in NAME's.

```lisp
(def:fexpr quoted-count (args) (length args))
=> QUOTED-COUNT
(quoted-count a (b c) "d")
=> 3
(apply-quoted-count '(1 2))
=> 2
(def:fexpr eval-first (args env) (fexpr-eval (first args) env))
=> EVAL-FIRST
(let ((x 1) (y 2)) (eval-first (+ x y)))
=> 3
(let ((x 1)) (eval-first (setq x 7)) x)
=> 7
(apply-eval-first '((+ 1 1)))
=> 2
```

### fexpr-eval

**Kind:** function.

**Syntax:** `(fexpr-eval form &optional environment)`

Evaluates FORM as `eval` does, with the lexical variables that
ENVIRONMENT, the second parameter of a [`def:fexpr`](#deffexpr), captured
in scope. FORM can read those variables and set them. Without
ENVIRONMENT, the same as `eval`.

```lisp
(fexpr-eval '(+ 1 2))
=> 3
(def:fexpr bump (args env) (fexpr-eval `(incf ,(first args)) env))
=> BUMP
(let ((n 41)) (bump n) n)
=> 42
```

### def:print-object-method

**Kind:** macro.

**Syntax:** `(def:print-object-method (class &key identity type package) (self [stream]) [[declaration* | documentation]] form*)`

Defines a `print-object` method for CLASS that prints the object with
`print-unreadable-object`, with `:type` TYPE and `:identity` IDENTITY (both
true by default), and FORMs printing in between. Without STREAM, FORMs
print to `*standard-output*`, which is bound to the stream. With PACKAGE,
a package name, `*package*` is bound to that package around FORMs.

```lisp
(defclass point () ((x :initarg :x)))
=> #<STANDARD-CLASS BAPHOMET-DOCS::POINT>
(def:print-object-method (point :identity nil) (p)
  (format t "x=~a" (slot-value p 'x)))
=> #<STANDARD-METHOD COMMON-LISP:PRINT-OBJECT (POINT T) {...
(prin1-to-string (make-instance 'point :x 3))
=> "#<POINT x=3>"
(def:print-object-method (point :identity nil :type nil :package :keyword) (p stream)
  (prin1 'car stream))
=> #<STANDARD-METHOD COMMON-LISP:PRINT-OBJECT (POINT T) {...
(prin1-to-string (make-instance 'point))
=> "#<COMMON-LISP:CAR>"
```

---

## Internal: parser rules

BAPHOMET also keeps an unexported registry of parser rules, by parser
context: `baphomet::in-parser-context`, `baphomet::defrule`,
`baphomet::parser-rules`, `baphomet::find-rule`, `baphomet::add-rule` and
`baphomet::clear-parser-context`. A rule is kept as data; nothing matches
or runs it yet, and the registry may change. It has no entries here
because it isn't exported.

---

Copyright &copy; 2008&ndash;2026, the [BAPHOMET Authors](https://github.com/thephoeron/baphomet#authors). Released under the [MIT License](https://github.com/thephoeron/baphomet/blob/main/LICENSE).

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
