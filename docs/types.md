# Types

The evaluation operators, the list types, and the structures that describe
code: modules, signatures, interfaces and implementations.

Examples on this page run in a package that uses `common-lisp` and
`baphomet`.

---

## Evaluation operators

An evaluation operator names how a function's arguments become its value.
Each one is both a macro, which declaims a function's type, and a type
specifier, which reads as `function`. The operators stand for different
ways of evaluating, but the type each makes is the same, so the compiler
doesn't see or check the difference. A [`signature`](#signature-signature-p-signature-eval-op-signature-name-signature-typed-lambda-list-signature-return-type)
keeps the operator it was made with.

| Operator | Reads as | How it evaluates |
|---|---|---|
| `=>` | returns | in the lexical environment, then returns to the caller |
| `->` | reduces to | a left fold: reduces the form from left to right |
| `<-` | reduces from | a right fold: reduces the form from right to left |
| `>>` | expands to | expands the form in place, destructively |
| `*>` | implicitly returns | serially, in the dynamic environment, usually because of structure or for side effects |
| `<*>` | captures an environment from bindings | a dynamic closure |

### =>, ->, <-, >>, *>, <*>

**Kind:** macros and type specifiers.

**Syntax:** `(=> name typed-lambda-list return-type)` as a macro;
`(=> typed-lambda-list return-type)` as a type specifier. The same for the
other five.

As a macro, each declaims the `ftype` of the function NAME: it expands to
`(eval-op op name typed-lambda-list return-type)`, which expands to
`(declaim (ftype (op typed-lambda-list return-type) name))`. As a type
specifier, `(op typed-lambda-list return-type)` is
`(function typed-lambda-list return-type)`.

```lisp
(=> twice (fixnum) fixnum)
(defun twice (x) (* 2 x))
=> TWICE
(twice 21)
=> 42
(macroexpand-1 '(-> head (list) t))
=> (EVAL-OP -> HEAD (LIST) T)
=> T
(subtypep '(=> (fixnum) fixnum) '(function (fixnum) fixnum))
=> T
=> T
(typep #'car '(<- (list) t))
;; signals ERROR
```

`typep` can't take a function type, as for any `function` type specifier
with arguments.

### eval-op

**Kind:** macro and type specifier.

**Syntax:** `(eval-op op name typed-lambda-list consequence)` as a macro;
`(eval-op typed-lambda-list consequence)` as a type specifier.

The macro declaims `(ftype (op typed-lambda-list consequence) name)`. The
type specifier is `(function typed-lambda-list consequence)`. The six
operators above are written with it.

```lisp
(macroexpand-1 '(eval-op => twice (fixnum) fixnum))
=> (DECLAIM (FTYPE (=> (FIXNUM) FIXNUM) TWICE))
=> T
(subtypep '(eval-op (fixnum) fixnum) '(function (fixnum) fixnum))
=> T
=> T
```

---

## List types

### proper-list, proper-list-p

**Kind:** type specifier and its predicate.

**Syntax:** `(proper-list &optional element-type)`;
`(proper-list-p thing &optional element-type)`

`proper-list` is a list that ends in `nil`, the empty list included; a
dotted or circular list isn't one. With ELEMENT-TYPE, it is a non-empty
proper list whose first element is of ELEMENT-TYPE. `proper-list-p`
returns true if THING is of type `(proper-list element-type)`.

```lisp
(proper-list-p '(1 2 3))
=> T
(proper-list-p '())
=> T
(proper-list-p '(1 2 . 3))
=> NIL
(proper-list-p (let ((l (list 1 2))) (setf (cddr l) l) l))
=> NIL
(proper-list-p '(1 a) 'integer)
=> T
(typep '(a 1) '(proper-list integer))
=> NIL
```

### property-list, property-list-p

**Kind:** type specifier and its predicate.

**Syntax:** `(property-list &optional element-type)`;
`(property-list-p thing)`

`property-list` is a proper list of even length whose keys are keywords,
the empty list included. With ELEMENT-TYPE, it is a non-empty one whose
first value is of ELEMENT-TYPE. `property-list-p` returns true if THING is
of type `property-list`.

```lisp
(property-list-p '(:a 1 :b 2))
=> T
(property-list-p '(:a 1 :b))
=> NIL
(property-list-p '(a 1))
=> NIL
(typep '(:a 1 :b x) '(property-list integer))
=> T
```

### association-list, association-list-p

**Kind:** type specifier and its predicate.

**Syntax:** `(association-list &optional key-type element-type)`;
`(association-list-p thing &optional key-type element-type)`

`association-list` is a proper list whose elements are conses or `nil`,
the empty list included. Its first entry, if it has one, must have a key of
KEY-TYPE (by default `string-designator`) and a datum of ELEMENT-TYPE (by
default any). Only the first entry's types are checked.

```lisp
(association-list-p '((a . 1) (b . 2)))
=> T
(association-list-p '((1 . a)))
=> NIL
(association-list-p '((1 . a)) 'integer)
=> T
(association-list-p '((a . 1) . 2))
=> NIL
(typep '(nil (a . 1)) 'association-list)
=> T
```

### string-designator, string-designator-p

**Kind:** type specifier and its predicate.

**Syntax:** `string-designator`; `(string-designator-p thing)`

A string designator is a string, a symbol or a character: what
`cl:string` accepts.

```lisp
(string-designator-p "abc")
=> T
(string-designator-p #\a)
=> T
(string-designator-p 'abc)
=> T
(string-designator-p 12)
=> NIL
```

### ensure-symbol

**Kind:** function.

**Syntax:** `(ensure-symbol name &optional package)` → symbol, status

Interns the string NAME designates in PACKAGE (by default the current
package) and returns the symbol and its status there, as `cl:intern` does.

```lisp
(ensure-symbol :cons :cl)
=> CONS
=> :EXTERNAL
(ensure-symbol "CAR")
=> CAR
=> :INHERITED
```

---

## Modules, signatures, interfaces and implementations

These structures describe a unit of code and the functions it offers.
BAPHOMET defines them; it doesn't yet use them itself, except that
`def:definer` keeps a `signature` on each definer class.

### module, make-module, module-p, module-unit, module-symspace

**Kind:** structure type, its constructor, predicate and accessors.

**Syntax:** `(make-module &key unit symspace)`; `(module-p object)`;
`(module-unit module)`; `(module-symspace module)`

A module holds UNIT, a function or `nil` (by default `nil`), and
SYMSPACE, a hash table of the symbols it defines (by default a new `equal`
hash table). The accessors work with `setf`.

```lisp
(defparameter *m* (make-module))
=> *M*
(module-p *m*)
=> T
(module-unit *m*)
=> NIL
(hash-table-count (module-symspace *m*))
=> 0
(setf (module-unit *m*) #'identity)
=> #<FUNCTION IDENTITY>
(make-module :unit 12)
;; signals TYPE-ERROR
```

### signature, signature-p, signature-eval-op, signature-name, signature-typed-lambda-list, signature-return-type

**Kind:** constructor function, type specifier, predicate and read-only
accessors of a structure kept as a list.

**Syntax:** `(signature eval-op name typed-lambda-list return-type)`;
`(signature-p object)`; `(signature-eval-op signature)` and the other
three readers.

A signature is the list `(signature eval-op name typed-lambda-list
return-type)`. As a type specifier, `signature` is `(or list null)`.

```lisp
(defparameter *s* (signature '=> 'twice '(fixnum) 'fixnum))
=> *S*
*s*
=> (SIGNATURE => TWICE (FIXNUM) FIXNUM)
(signature-p *s*)
=> T
(list (signature-eval-op *s*) (signature-name *s*)
      (signature-typed-lambda-list *s*) (signature-return-type *s*))
=> (=> TWICE (FIXNUM) FIXNUM)
(typep *s* 'signature)
=> T
```

### interface, interface-p, i-name, i-module, i-signature, i-implementations

**Kind:** constructor function, predicate and accessors of a structure
kept as a list.

**Syntax:** `(interface name module signature)`; `(interface-p object)`;
`(i-name interface)` and the other three accessors.

An interface is the list `(interface name module signature
implementations)`. NAME is a string or `nil`, MODULE a `module` or `nil`,
SIGNATURE a `signature`, and IMPLEMENTATIONS a hash table or `nil` (the
constructor leaves it `nil`). The accessors work with `setf`.

```lisp
(defparameter *i* (interface "twice" nil *s*))
=> *I*
(interface-p *i*)
=> T
(i-name *i*)
=> "twice"
(i-signature *i*)
=> (SIGNATURE => TWICE (FIXNUM) FIXNUM)
(list (i-module *i*) (i-implementations *i*))
=> (NIL NIL)
```

### implementation, make-implementation, implementation-p, implementation-assertions, implementation-interface, implementation-machine-code

**Kind:** structure type, its constructor, predicate and accessors.

**Syntax:** `(make-implementation &key assertions interface machine-code)`;
`(implementation-p object)`; `(implementation-assertions implementation)`
and the other two accessors.

An implementation of an interface: its ASSERTIONS, its INTERFACE and its
MACHINE-CODE, all untyped and `nil` by default. The accessors work with
`setf`.

```lisp
(defparameter *impl* (make-implementation :interface *i*))
=> *IMPL*
(implementation-p *impl*)
=> T
(i-name (implementation-interface *impl*))
=> "twice"
(list (implementation-assertions *impl*) (implementation-machine-code *impl*))
=> (NIL NIL)
```

---

Copyright &copy; 2008&ndash;2026, the [BAPHOMET Authors](https://github.com/thephoeron/baphomet#authors). Released under the [MIT License](https://github.com/thephoeron/baphomet/blob/main/LICENSE).

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
