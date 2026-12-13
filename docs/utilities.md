# Utilities

Small functions and macros for lists, property lists and definition
bodies, which the definers use and which are exported for definers of your
own.

Examples on this page run in a package that uses `common-lisp` and
`baphomet`.

---

## Lists and property lists

### ensure-list

**Kind:** function.

**Syntax:** `(ensure-list form)` → list

Returns FORM if it is a list, and otherwise a list of FORM.

```lisp
(ensure-list '(a b))
=> (A B)
(ensure-list 'a)
=> (A)
(ensure-list nil)
=> NIL
```

### ensure-plist

**Kind:** function.

**Syntax:** `(ensure-plist form)` → property list

Returns FORM as a property list: `nil` and a property list as they are, an
association list and a hash table converted, keeping an association list's
order.

**Signals:** an error when FORM is none of these.

```lisp
(ensure-plist '(:a 1 :b 2))
=> (:A 1 :B 2)
(ensure-plist '((:a . 1) (:b . 2)))
=> (:A 1 :B 2)
(let ((table (make-hash-table)))
  (setf (gethash :a table) 1)
  (ensure-plist table))
=> (:A 1)
(ensure-plist 12)
;; signals ERROR
```

### ensure-function

**Kind:** function.

**Syntax:** `(ensure-function form)` → function designator or lambda form

The function a function-designating FORM names, without evaluating it:
the name in `(function name)` or `(quote name)`, and FORM itself when it
is an atom or a `lambda` form. The definers use it on the `:test` option.

**Signals:** an error for any other form.

```lisp
(ensure-function '#'equal)
=> EQUAL
(ensure-function ''equal)
=> EQUAL
(ensure-function '(lambda (x) x))
=> (LAMBDA (X) X)
(ensure-function '(compose f g))
;; signals ERROR
```

### assoc-val

**Kind:** function.

**Syntax:** `(assoc-val item alist)` → datum

The datum of ITEM's entry in ALIST, compared with `eql`. Returns `nil` when
ITEM has no entry, and `:no-value` when its entry's datum is `nil`, so that
the two can be told apart.

```lisp
(assoc-val 'b '((a . 1) (b . 2)))
=> 2
(assoc-val 'c '((a . 1) (b . 2)))
=> NIL
(assoc-val 'a '((a)))
=> :NO-VALUE
```

### assoc-val-if, assoc-val-if-not

**Kind:** functions.

**Syntax:** `(assoc-val-if predicate alist &key key)`;
`(assoc-val-if-not predicate alist &key key)`

`assoc-val-if` calls PREDICATE with no arguments and, if it returns true,
returns `(assoc-val key alist)`; otherwise `nil`. `assoc-val-if-not` does
so when PREDICATE returns false. PREDICATE is a condition on the caller's
state, not a test of the entries; KEY is the item to look up.

```lisp
(assoc-val-if (constantly t) '((a . 1)) :key 'a)
=> 1
(assoc-val-if (constantly nil) '((a . 1)) :key 'a)
=> NIL
(assoc-val-if-not (constantly nil) '((a . 1)) :key 'a)
=> 1
```

---

## Definition bodies

### parse-components

**Kind:** function.

**Syntax:** `(parse-components body)` → `(declarations documentation forms)`

Splits BODY, a function-like body, into its declarations, its
documentation string, and the forms after them. A string is documentation
only if a form follows it, as in `defun`.

```lisp
(parse-components '((declare (fixnum x)) "Doubles X." (* 2 x)))
=> (((DECLARE (FIXNUM X))) "Doubles X." ((* 2 X)))
(parse-components '("just a string"))
=> (NIL NIL ("just a string"))
```

### with-components

**Kind:** macro.

**Syntax:** `(with-components (declarations docstring rest) target-body &body body)`

Evaluates TARGET-BODY, splits it with `parse-components`, and evaluates
BODY with DECLARATIONS, DOCSTRING and REST bound to its parts.

```lisp
(with-components (declarations docstring forms) '("Doc." (declare (ignore y)) (1+ y))
  (list (length declarations) docstring forms))
=> (1 "Doc." ((1+ Y)))
```

### when-let

**Kind:** macro.

**Syntax:** `(when-let (var test) &body body)`

Binds VAR to the value of TEST and evaluates BODY when it is true.

```lisp
(when-let (x (find 3 '(1 2 3))) (* x 10))
=> 30
(when-let (x (find 4 '(1 2 3))) (* x 10))
=> NIL
```

### with-unique-names

**Kind:** macro.

**Syntax:** `(with-unique-names ({var | (var prefix)}*) &body body)`

Evaluates BODY with each VAR bound to a fresh uninterned symbol made by
`gensym`, named after VAR or after the string PREFIX designates. Used in
macros to keep generated variables apart from the caller's.

```lisp
(with-unique-names (x (y "COUNT"))
  (list (symbol-package x) (string= "COUNT" (symbol-name y) :end2 5)))
=> (NIL T)
```

On LispWorks, BAPHOMET uses LispWorks' own `with-unique-names` and doesn't
export one; that build hasn't been tested.

---

Copyright &copy; 2008&ndash;2026, the [BAPHOMET Authors](https://github.com/thephoeron/baphomet#authors). Released under the [MIT License](https://github.com/thephoeron/baphomet/blob/main/LICENSE).

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
