# Definers

The definer protocol: the classes a definer is made of, the generic
functions that initialize and expand it, and the functions that check its
options. The built-in definers are on [Definition forms](definition-forms.md);
`def:definer`, which makes new ones, is on [DEF](def.md).

A definer is an instance of a subclass of `definer` whose metaclass is
`definer-class`. It is made from a definition's options and forms;
`initialize-definer` reads them into its slots and checks the options, and
`expand-definer` returns the definition's expansion.

Options are written as a list whose first element is a symbol whose
name's letters are option characters, or `nil` for none, followed by a
property list of extra options: `(:ie)`, `(nil :documentation "...")`,
`(:e :prefix "the-")`. A list whose first element isn't such a symbol is
all extra options.

Examples on this page run in a package that uses `common-lisp` and
`baphomet`, and share this definer:

```lisp
(defparameter *d*
  (initialize-definer
   (make-instance 'function-definer :options '(:ie) :forms '(twice (x) (* 2 x)))))
```

---

## Classes

### definer

**Kind:** class (a funcallable standard class, of metaclass `definer-class`).

**Syntax:** `(make-instance class &key name options signature expansion-env call-form forms)`

The superclass of every definer. Its slots, each `nil` by default and each
with an accessor that works with `setf`:

| Initarg | Accessor | Holds |
|---|---|---|
| `:name` | `name-of` | The name being defined |
| `:options` | `options-of` | The options; after `initialize-definer`, the option characters, as the symbol's name spells them |
| `:signature` | `signature-of` | A `signature` (from `def:definer`'s macros) |
| `:expansion-env` | `expansion-env-of` | The macro environment (from `def:definer`'s macros) |
| `:call-form` | `call-form-of` | The whole definition form (from `def:definer`'s macros) |
| `:forms` | `forms-of` | The definition's forms after its options |

A definer prints as `#<CLASS definer NAME>`.

```lisp
*d*
=> #<FUNCTION-DEFINER definer TWICE>
(typep *d* 'definer)
=> T
(functionp *d*)
=> T
```

### name-of, options-of, signature-of, expansion-env-of, call-form-of, forms-of

**Kind:** generic functions (slot accessors of `definer`), with `setf`.

**Syntax:** `(name-of definer)`, and so on.

```lisp
(list (name-of *d*) (options-of *d*) (forms-of *d*))
=> (TWICE (#\I #\E) (TWICE (X) (* 2 X)))
(list (signature-of *d*) (expansion-env-of *d*) (call-form-of *d*))
=> (NIL NIL NIL)
```

### definer-class

**Kind:** class (the metaclass of definers; a subclass of
`funcallable-standard-class`).

**Syntax:** `(defclass name (superclasses) (slots) (:metaclass definer-class))`

Holds a definer class's own description, which `def:definer` fills in:
its name, option characters, signature, expansion environment, the
`def:definer` form that made it, and that form's body. Each slot is `nil`
by default.

```lisp
(class-of (find-class 'function-definer))
=> #<STANDARD-CLASS BAPHOMET:DEFINER-CLASS>
```

### definer-name-of, definer-options-of, definer-signature-of, definer-expansion-env-of, definer-call-form-of, definer-forms-of

**Kind:** generic functions (slot accessors of `definer-class`), with `setf`.

**Syntax:** `(definer-name-of class)`, and so on.

```lisp
(definer-options-of (find-class 'function-definer))
=> NIL
```

The built-in definer classes leave these `nil`; [DEF](def.md) shows them
filled in.

### keyword-definer

**Kind:** class (a subclass of `definer`).

An abstract definer with no methods of its own, meant for definers of
keyword-named definitions. Nothing in BAPHOMET uses it yet.

```lisp
(subtypep 'keyword-definer 'definer)
=> T
=> T
```

### definer-type

**Kind:** function.

**Syntax:** `(definer-type definer)` → symbol

The name of DEFINER's class.

```lisp
(definer-type *d*)
=> FUNCTION-DEFINER
```

### get-definer

**Kind:** function.

**Syntax:** `(get-definer name &optional package)` → class

The definer class named `<NAME>-DEFINER`, where NAME is a string
designator, looked up in PACKAGE (by default the current package) and then
in `baphomet`. It never interns a symbol.

**Signals:** an error when there is no such class.

```lisp
(get-definer :struct)
=> #<DEFINER-CLASS BAPHOMET:STRUCT-DEFINER>
(get-definer "no-such")
;; signals ERROR
```

### `*language*`

**Kind:** special variable.

**Syntax:** `*language*`, by default `:common-lisp`.

The language whose types `def:definer` makes type-packages for: its name
begins each type-package's `<LANGUAGE>.TYPES.<NAME>` nickname.

```lisp
*language*
=> :COMMON-LISP
```

---

## The protocol

### initialize-definer

**Kind:** generic function.

**Syntax:** `(initialize-definer definer)` → definer

Reads DEFINER's forms into its slots and checks its options. The method on
`definer` returns DEFINER unchanged; every built-in definer has its own.

```lisp
(name-of (initialize-definer
          (make-instance 'macro-definer :options '(:e) :forms '(m (x) x))))
=> M
```

### expand-definer

**Kind:** generic function.

**Syntax:** `(expand-definer definer)` → form

The expansion of an initialized DEFINER. The method on `definer` returns
DEFINER itself.

```lisp
(expand-definer *d*)
=> (PROGN (DECLAIM (INLINE TWICE)) (DEFUN TWICE (X) (* 2 X)) (EXPORT 'TWICE))
```

### available-definer-options

**Kind:** generic function.

**Syntax:** `(available-definer-options definer)` → list of characters

The option characters DEFINER accepts. The method on `definer` returns
`nil`.

```lisp
(available-definer-options *d*)
=> (#\i #\o #\d #\e)
```

### restricted-definer-options

**Kind:** generic function.

**Syntax:** `(restricted-definer-options definer)` → list of lists of characters

The combinations of option characters that can't be used together. The
method on `definer` returns `nil`.

```lisp
(restricted-definer-options *d*)
=> ((#\o #\d))
```

---

## Options

### validate-definer-options

**Kind:** function.

**Syntax:** `(validate-definer-options definer &optional extra-options-writer)`

Splits DEFINER's options into option characters and extra options, checks
them, and sets `options-of` to the characters. The extra options go to
EXTRA-OPTIONS-WRITER, a function of the definer and the extra options; an
initialization method calls this with the writer for its extra options.

**Signals:** an error for extra options with no EXTRA-OPTIONS-WRITER, and
for a restricted combination of characters.

```lisp
(let ((d (make-instance 'function-definer :options '(:ie))))
  (validate-definer-options d)
  (options-of d))
=> (#\I #\E)
(validate-definer-options (make-instance 'function-definer :options '(:od)))
;; signals ERROR
(validate-definer-options (make-instance 'function-definer :options '(nil :x 1)))
;; signals ERROR
```

### has-option-p

**Kind:** function.

**Syntax:** `(has-option-p definer option)` → generalized boolean

True if the option character OPTION is among DEFINER's options, in either
case.

```lisp
(and (has-option-p *d* #\e) t)
=> T
(has-option-p *d* #\o)
=> NIL
```

### oerror

**Kind:** function.

**Syntax:** `(oerror format-control options definer &rest arguments)`

Signals an error with FORMAT-CONTROL, whose first three arguments are
OPTIONS, DEFINER's name and DEFINER's type, then ARGUMENTS.

```lisp
(handler-case (oerror "Bad ~s in ~s of type ~s." '(:x) *d*)
  (error (c) (princ-to-string c)))
=> "Bad (:X) in TWICE of type FUNCTION-DEFINER."
```

### ensure-boolean-option, ensure-string-option, ensure-function-option

**Kind:** functions.

**Syntax:** `(ensure-boolean-option definer keyword value)`, and the same
for the other two.

Option validators for `make-option-writer`. `ensure-boolean-option` and
`ensure-string-option` return VALUE if it is a boolean, or a string, and
signal an error naming KEYWORD otherwise. `ensure-function-option` returns
VALUE if it is a `function` or `lambda` form, and otherwise the form
`(fdefinition value)`.

**Signals:** `ensure-boolean-option` and `ensure-string-option` signal an
error for a value of the wrong type.

```lisp
(ensure-boolean-option *d* :print-type t)
=> T
(ensure-string-option *d* :prefix 'p)
;; signals ERROR
(ensure-function-option *d* :test '#'equal)
=> #'EQUAL
(ensure-function-option *d* :test ''equal)
=> (FDEFINITION 'EQUAL)
```

### make-option-writer

**Kind:** macro.

**Syntax:** `(make-option-writer slot-writer &optional validator)`

A function of a definer, an option keyword and a value that sets
`(slot-writer definer)` to the value, passed first through VALIDATOR when
there is one. Both are function names, not evaluated.

```lisp
(funcall (make-option-writer name-of ensure-string-option) *d* :name "renamed")
=> "renamed"
(name-of *d*)
=> "renamed"
(setf (name-of *d*) 'twice)
=> TWICE
```

### combine-option-writers

**Kind:** function.

**Syntax:** `(combine-option-writers option-writers)` → function

A writer of extra options for `validate-definer-options`, made from
OPTION-WRITERS, a property list from option keywords to writers. It calls
the writer of each keyword in the extra options. It doesn't change the
list it is given.

**Signals:** an error, from the function it returns, for an extra option
with no writer.

```lisp
(let ((writer (combine-option-writers
               (list :name (make-option-writer name-of)))))
  (funcall writer *d* '(:name thrice))
  (name-of *d*))
=> THRICE
(funcall (combine-option-writers '()) *d* '(:nope 1))
;; signals ERROR
```

---

Copyright &copy; 2008&ndash;2026, the [BAPHOMET Authors](https://github.com/thephoeron/baphomet#authors). Released under the [MIT License](https://github.com/thephoeron/baphomet/blob/main/LICENSE).

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
