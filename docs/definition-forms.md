# Definition forms

The built-in definers: one class for each kind of Common Lisp definition,
and the functions they share. Each takes a definition's options and forms,
and expands to the standard definition form with its options applied.

| Character | Option | Definers |
|---|---|---|
| `e` | export the name | all but `print-object-definer` and `setf-definer` |
| `i` | declaim the function inline | `function-definer` |
| `o` | declare `(optimize (speed 3) (debug 0) (safety 2))` | function-like definers |
| `d` | declare `(optimize (speed 0) (debug 3))` | function-like definers |
| `a` | export the accessors | `class-definer`, `condition-definer`, `struct-definer` |
| `s` | export the slot names | `class-definer`, `condition-definer`, `struct-definer` |
| `n` | add an initarg to each slot that has none | `class-definer`, `condition-definer` |
| `c` | add an accessor to each slot that has none | `class-definer`, `condition-definer` |
| `r` | add a reader to each slot that has none | `class-definer`, `condition-definer` |
| `w` | add a writer to each slot that has none | `class-definer`, `condition-definer` |
| `m` | define a `make-<name>` constructor | `class-definer`, `condition-definer` |

`o` and `d` can't be used together.

Examples on this page run in a package that uses `common-lisp` and
`baphomet`, and use this function:

```lisp
(defun expand (class options forms)
  (expand-definer (initialize-definer (make-instance class :options options :forms forms))))
```

---

## Functions and macros

### function-definer

**Kind:** class (a definer).

**Forms:** `(name lambda-list [[declaration* | documentation]] form*)`

**Options:** `i`, `o`, `d`, `e`.

Expands to `defun`.

```lisp
(expand 'function-definer '(:ie) '(twice (x) "Doubles X." (* 2 x)))
=> (PROGN (DECLAIM (INLINE TWICE)) (DEFUN TWICE (X) "Doubles X." (* 2 X)) (EXPORT 'TWICE))
(expand 'function-definer '(:o) '(twice (x) (* 2 x)))
=> (PROGN (DEFUN TWICE (X) (DECLARE (OPTIMIZE (SPEED 3) (DEBUG 0) (SAFETY 2))) (* 2 X)))
```

### macro-definer

**Kind:** class (a `function-definer`).

**Forms:** as `function-definer`'s. **Options:** `o`, `d`, `e`.

Expands to `defmacro`.

```lisp
(expand 'macro-definer '(:e) '(swap (a b) `(rotatef ,a ,b)))
=> (PROGN (DEFMACRO SWAP (A B) `(ROTATEF ,A ,B)) (EXPORT 'SWAP))
```

### compiler-macro-definer

**Kind:** class (a `macro-definer`).

**Forms:** as `function-definer`'s. **Options:** `o`, `d`, `e`.

Expands to `define-compiler-macro`.

```lisp
(expand 'compiler-macro-definer '() '(twice (&whole form x) (if (numberp x) (* 2 x) form)))
=> (PROGN (DEFINE-COMPILER-MACRO TWICE (&WHOLE FORM X) (IF (NUMBERP X) (* 2 X) FORM)))
```

### method-definer

**Kind:** class (a `function-definer`).

**Forms:** as `function-definer`'s, with a specialized lambda list.
**Options:** `o`, `d`, `e`; the extra options are the method's qualifiers.

Expands to `defmethod`: Closer to MOP's, which BAPHOMET uses in place of
`cl:defmethod`, as with `defgeneric` below.

```lisp
(expand 'method-definer '(nil :around) '(area ((s square)) (call-next-method)))
=> (PROGN (CLOSER-MOP:DEFMETHOD AREA :AROUND ((S SQUARE)) (CALL-NEXT-METHOD)))
```

### generic-definer

**Kind:** class (a `function-definer`).

**Forms:** `(name lambda-list option*)`, the options of `defgeneric`.
**Options:** `o`, `d`, `e`.

Expands to `defgeneric`, with any declarations among the options moved
after the others' declarations.

```lisp
(expand 'generic-definer '(:e) '(area (shape) (:documentation "The area of SHAPE.")))
=> (PROGN (CLOSER-MOP:DEFGENERIC AREA (SHAPE) (:DOCUMENTATION "The area of SHAPE.")) (EXPORT 'AREA))
```

### type-definer

**Kind:** class (a `function-definer`).

**Forms:** as `function-definer`'s, with a `deftype` lambda list.
**Options:** `e`.

Expands to `deftype`.

```lisp
(expand 'type-definer '(:e) '(digit () '(integer 0 9)))
=> (PROGN (DEFTYPE DIGIT () '(INTEGER 0 9)) (EXPORT 'DIGIT))
```

### print-object-definer

**Kind:** class (a `function-definer`).

**Forms:** `(class-name (self [stream]) [[declaration* | documentation]] form*)`

**Options:** `o`, `d`; extra options `:print-identity` and `:print-type`
(booleans) and `:package`.

Expands to `def:print-object-method`, which defines a `print-object`
method that prints the object unreadably.

**Signals:** an error from `initialize-definer` when the lambda list has
more than two variables.

```lisp
(expand 'print-object-definer '(nil :print-identity nil) '(point (p stream) (princ (point-x p) stream)))
=> (PROGN (DEF:PRINT-OBJECT-METHOD (POINT :IDENTITY NIL) (P STREAM) (PRINC (POINT-X P) STREAM)))
```

### setf-definer

**Kind:** class (a `function-definer`).

**Forms:** `(access-fn lambda-list (new-value) [[declaration* | documentation]] form*)`

**Options:** `o`, `d`.

Expands to the long form of `defsetf`.

**Signals:** an error from `initialize-definer` when the third form isn't
a list of one symbol.

```lisp
(expand 'setf-definer '() '(head (cell) (new) `(setf (car ,cell) ,new)))
=> (DEFSETF HEAD (CELL) (NEW) `(SETF (CAR ,CELL) ,NEW))
```

### declare-optimize, declare-debug

**Kind:** generic functions.

**Syntax:** `(declare-optimize definer)`; `(declare-debug definer)`

The declarations the `o` and `d` options add. Define methods on them to
change those of a definer class of your own.

```lisp
(declare-optimize (make-instance 'function-definer))
=> (DECLARE (OPTIMIZE (SPEED 3) (DEBUG 0) (SAFETY 2)))
(declare-debug (make-instance 'function-definer))
=> (DECLARE (OPTIMIZE (SPEED 0) (DEBUG 3)))
```

### initialize-function-like-definer, expand-function-like-definer

**Kind:** functions.

**Syntax:** `(initialize-function-like-definer definer &optional extra-options-writer)`;
`(expand-function-like-definer definer function &key method-qualifiers)`

The shared steps of the function-like definers.
`initialize-function-like-definer` reads `(name lambda-list . body)` into
the definer's name, `lambda-list-of` and `body-of`, and validates the
options with EXTRA-OPTIONS-WRITER. `expand-function-like-definer` expands
to FUNCTION (such as `defun`), applying the `i`, `o`, `d` and `e` options.

```lisp
(let ((d (make-instance 'function-definer :options '(:e) :forms '(f (x) x))))
  (initialize-function-like-definer d)
  (expand-function-like-definer d 'defun))
=> (PROGN (DEFUN F (X) X) (EXPORT 'F))
```

---

## Variables

### variable-definer

**Kind:** class (a definer; the superclass of the four below).

**Forms:** `(name [value])`. **Options:** `e`.

It has no expansion of its own.

```lisp
(available-definer-options (make-instance 'variable-definer))
=> (#\e)
```

### constant-definer

**Kind:** class (a `variable-definer`).

**Forms:** `(name value)`. **Options:** `e`; extra options
`:documentation` (a string) and `:test` (a function, by default `eql`).

Expands to `defconstant` in an `eval-when`. When the constant is already
defined, the value is compared with TEST, and the old value kept if they
match; otherwise a continuable error is signalled.

**Signals:** an error from `initialize-definer` when there is no value.

```lisp
(eval (expand 'constant-definer '(nil :documentation "Seven.") '(+seven+ 7)))
=> +SEVEN+
+seven+
=> 7
(eval (expand 'constant-definer '() '(+seven+ 7)))
=> +SEVEN+
(expand 'constant-definer '() '(+none+))
;; signals ERROR
```

### load-time-constant-definer

**Kind:** class (a `variable-definer`).

**Forms:** `(name value)`. **Options:** `e`; extra options
`:documentation` and `:prefix` (a string, by default `"%"`).

Keeps VALUE, evaluated once, in a variable named PREFIX and NAME, and
defines NAME as a symbol macro reading it with `load-time-value`.

```lisp
(eval (expand 'load-time-constant-definer '() '(answer (* 6 7))))
=> ANSWER
answer
=> 42
%answer
=> 42
```

### special-variable-definer

**Kind:** class (a `variable-definer`).

**Forms:** `(name [value])`. **Options:** `e`; extra option
`:documentation`.

Proclaims NAME special and, unlike `defvar`, sets it to VALUE each time the
definition is evaluated, or leaves it unbound when there is no value.

```lisp
(eval (expand 'special-variable-definer '(nil :documentation "A count.") '(*count* 0)))
=> 0
(setf *count* 5)
=> 5
(eval (expand 'special-variable-definer '() '(*count* 0)))
=> 0
*count*
=> 0
```

### symbol-macro-definer

**Kind:** class (a `variable-definer`).

**Forms:** `(name expansion)`. **Options:** `e`.

Expands to `define-symbol-macro`.

**Signals:** an error from `initialize-definer` when there is no expansion.

```lisp
(expand 'symbol-macro-definer '(:e) '(here *default-pathname-defaults*))
=> (PROGN (DEFINE-SYMBOL-MACRO HERE *DEFAULT-PATHNAME-DEFAULTS*) (EXPORT 'HERE))
```

---

## Classes, conditions and structures

### class-definer

**Kind:** class (a definer).

**Forms:** `(name (superclass*) (slot-spec*) class-option*)`

**Options:** `e`, `a`, `s`, `n`, `c`, `r`, `w`, `m`; extra options
`:initarg-format`, `:accessor-format`, `:reader-format` and
`:writer-format`, format strings for the names the `n`, `c`, `r` and `w`
options make. Their defaults are `"~s"` for initargs and `"~s-of"` for the
rest. Each `~s` or `~a` is given the slot's name; the result is upcased,
so it doesn't depend on `*print-case*`.

Expands to `defclass`. Initargs are interned in `keyword`, and other names
in the current package.

**Signals:** an error from `initialize-definer` when the slot specs aren't
a list.

```lisp
(expand 'class-definer '(:nc) '(point () (x y)))
=> (PROGN (DEFCLASS POINT NIL ((X :INITARG :X :ACCESSOR X-OF) (Y :INITARG :Y :ACCESSOR Y-OF))))
(expand 'class-definer '(:r :reader-format "get-~a") '(point () (x)))
=> (PROGN (DEFCLASS POINT NIL ((X :READER GET-X))))
(eval (expand 'class-definer '(:ncm) '(point () (x y))))
=> MAKE-POINT
(x-of (make-point :x 1 :y 2))
=> 1
```

With both `r` and `w` and the default formats, a slot's reader and writer
get the same name; give one of them another format.

### condition-definer

**Kind:** class (a `class-definer`).

**Forms and options:** as `class-definer`'s.

Expands to `define-condition`; its `m` option makes the condition with
`make-condition`.

```lisp
(expand 'condition-definer '(:e) '(odd-error (error) ((n :initarg :n))))
=> (PROGN (DEFINE-CONDITION ODD-ERROR (ERROR) ((N :INITARG :N))) (EXPORT 'ODD-ERROR))
```

### struct-definer

**Kind:** class (a definer).

**Forms:** `(name-and-options [documentation] slot-description*)`, as for
`defstruct`. **Options:** `e`, `a`, `s`.

Expands to `defstruct`. The `a` option exports the accessors `defstruct`
makes, honouring a `:conc-name` option.

```lisp
(expand 'struct-definer '(:a) '((pair (:conc-name p-)) "Two things." left right))
=> (PROGN (DEFSTRUCT (PAIR (:CONC-NAME P-)) "Two things." LEFT RIGHT) (EXPORT '(P-LEFT P-RIGHT)))
```

### expand-class-like-definer

**Kind:** function.

**Syntax:** `(expand-class-like-definer definer function)`

The shared expansion of `class-definer` and `condition-definer`: FUNCTION
(`defclass` or `define-condition`) with the `e`, `s`, `a` and `m` options
applied.

```lisp
(let ((d (initialize-definer (make-instance 'class-definer :options '(:s) :forms '(point () (x y))))))
  (expand-class-like-definer d 'defclass))
=> (PROGN (DEFCLASS POINT NIL (X Y)) (EXPORT '(X Y)))
```

### ensure-slot-spec, ensure-slot-spec-initargs, ensure-slot-spec-accessors, ensure-slot-spec-readers, ensure-slot-spec-writers

**Kind:** functions.

**Syntax:** `(ensure-slot-spec definer test keyword format-accessor &optional package)`;
`(ensure-slot-spec-initargs definer)` and the other three.

`ensure-slot-spec` returns DEFINER's slot specs, each made a list, with
KEYWORD and a name added to each spec for which TEST is false. The name is
made from the format string FORMAT-ACCESSOR returns for DEFINER, and
interned in PACKAGE (by default the current package). The other four are
the `n`, `c`, `r` and `w` options' uses of it.

```lisp
(ensure-slot-spec-initargs
 (initialize-definer (make-instance 'class-definer :forms '(point () (x (y :initarg :why))))))
=> ((X :INITARG :X) (Y :INITARG :WHY))
```

### extract-slots, extract-class-accessors, extract-struct-accessors

**Kind:** functions.

**Syntax:** `(extract-slots definer)`; `(extract-class-accessors definer)`;
`(extract-struct-accessors definer)`

The slot names of an initialized class, condition or struct definer; the
accessor, reader and writer names in a class definer's slot specs, with a
writer `(setf name)` given as NAME; and the accessor names `defstruct`
makes for a struct definer, interned in the current package.

```lisp
(let ((d (initialize-definer
          (make-instance 'class-definer :forms '(point () ((x :reader get-x :writer (setf x-of))))))))
  (list (extract-slots d) (sort (extract-class-accessors d) #'string<)))
=> ((X) (GET-X X-OF))
(extract-struct-accessors
 (initialize-definer (make-instance 'struct-definer :forms '((pair (:conc-name)) left right))))
=> (LEFT RIGHT)
```

---

Copyright &copy; 2008&ndash;2026, the [BAPHOMET Authors](https://github.com/thephoeron/baphomet#authors). Released under the [MIT License](https://github.com/thephoeron/baphomet/blob/main/LICENSE).

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
