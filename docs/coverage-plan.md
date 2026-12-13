# BAPHOMET: a plan to cover all of Common Lisp

Written 2026-12-13 by Claude (Anthropic), for "the Phoeron" Colin J.E. Lupton.
This is a plan only. No code is written and PR 1 is untouched. It starts
from BAPHOMET as it stands on the PR 1 branch (commit c671a04, version 0.2.0).

## The principle

Packages-as-types is BAPHOMET's own formalism, built to extend the Common
Lisp standard rather than to stay bound by it. Colin set this rule for the
plan on 2026-12-13.

- **The standard decides what must be covered:** every standard type,
  every defining form, and every symbol of the COMMON-LISP package.
- **BAPHOMET's own conventions decide how each one is modelled:** package
  names, nesting, the class or descriptor behind each type-package, and
  what the generic interface does.
- **A choice below that still follows the standard says why.** Section 8
  lists those places.

## 1. What the repo says about Quicksilver and the left-out types

The README's 2022 note, word for word, as committed on 2022-03-27
(commits c93051c and 4a37e0e):

> I've excluded the following type-categories from this code-dump, because they
> depend on or are dependencies for unreleased Black Brane software:
>
> - primitives
> - environments
> - namespaces
> - readtables
> - interfaces
> - sequences
> - categories
> - domains
> - models
> - analogues
> - metamachines
> - machines
>
> Some code was extracted from `BAPHOMET` and moved to the Quicksilver quantum
> compiler suite, but it will be returned to this library because it's needed here
> as part of the support for the packages-as-types convention.

Quicksilver also appears in the README's History section ("got hoodwinked
into adopting the packages-as-types convention for the Blackfire and
Quicksilver projects"). No other file or commit names it. I searched the
whole history with `git log -S`.

Other notes in the repo that bear on coverage:

- **Commit 5bf8596 (yours, before the 2022 dump went public):** "Add rest of
  Common Lisp symbols to exports of type-packages. Still need to
  specially-handle lambda-list keywords, special variables, and REPL-shortcut
  symbols." Those are exactly the CL symbols that no type-package exports
  today (section 3.3).
- **Comments in packages.lisp:**
  - "Funcallables are directly re-exported".
  - "Declarations can be directly re-exported too".
  - "Other objects/types share a generic interface".
  - "A valid Type-Specifier is the name of a defined type, class, struct,
    condition, or one of the symbols below as the operator of a compound type
    specifier".
  - "Will need to create type-packages for double, long, short, and single
    floats, and reexport them in cl/float, and likewise for cl/constant/float.
    Ech."
- **The original DEF package (commit c93051c):** under the heading "Object
  Model of Common Lisp (plus Black Brane extensions)", it exported a long list
  of intended definition forms. It included `function`, `macro-function`,
  `compiler-macro`, `generic-function`, `method`, `class`, `struct`,
  `condition`, `type`, `variable`, `constant`, `symbol-macro`, `package`,
  `setf`, `place`, `accessor`, `reader`, `writer`, `printer`, `slot`,
  `metaclass` and the lambda-list kinds. These were among the 127 exports
  PR 1 removed because nothing defined them.
- **c93051c also had a `common-lisp/iterator` type-package.** You removed it
  yourself in commit 00de045.
- **c93051c had a commented-out generic `definer` macro**, in the DEMACS style
  `(definer (name . options) ...)`, and a commented-out `def:definition`.
  These were the old entry points to the built-in definers.

**What this tells us:**

1. **The missing code isn't on GitHub.** I cloned
   github.com/thephoeron/open-quicksilver, your public Quicksilver repo. It is
   a skeleton from 2022-02-07: an empty `quicksilver.lisp`, two empty `.asd`
   files, a two-line README and the licence. None of the extracted BAPHOMET
   code is in it, and GitHub code search finds no BAPHOMET-style code in your
   other repos. If the code survives, it's in the PlasticSCM repo the dump
   came from, or in Black Brane's private code. I can't reach either.
2. **The left-out categories are Black Brane's, not Common Lisp's,** with
   three exceptions. Readtables, sequences and environments are Common Lisp
   types. `common-lisp/sequence` and `common-lisp/environment` exist as empty
   type-packages, and readtables have none. The other nine (primitives,
   namespaces, interfaces, categories, domains, models, analogues,
   metamachines, machines) match the DEF exports for models, machines,
   domains, analogues and category theory. They belong to Black Brane's
   modelling layer. They come in at v0.4 or later, as future support for
   open-blackfire (D7, phase 8). This plan does not design them.
3. **The remaining CL symbol gaps are ones you already named,** in commit
   5bf8596.

## 2. What exists now

### 2.1 Type-packages

There are 57 packages named `common-lisp/...`, all defined in `packages.lisp`.
Only `common-lisp/generic-interface` has a file of its own,
`type-packages/generic-interface.lisp`. That file defines seven generic
functions with no methods: `instancep`, `new`, `redefine`, `copy`,
`initialize`, `collapse` and `invoke`.

They fall into three kinds.

**A. Kind packages: they re-export CL symbols by what the symbol names.**

| Type-package | Exports | Covers |
|---|---|---|
| `special-operator` | 25 | all 25 special operators |
| `function` | 544 | ordinary functions |
| `accessor-function` | 67 | setf-able accessors (`aref`, `car` … `values`) |
| `macro-function` | 88 | standard macros, including all 18 `def…` macros |
| `local-function` | 2 | `call-next-method`, `next-method-p` |
| `local-macro` | 5 | `call-method`, `make-method`, `loop-finish`, `pprint-pop`, `pprint-exit-if-list-exhausted` |
| `generic-function` | 24 | standard generic functions |
| `method` | 24 | the same 24 names as `generic-function`, re-exported |
| `declaration` | 10 | declaration identifiers |
| `declaration/optimize/quality` | 5 | optimize qualities |
| `type` | 30 | type names that aren't classes (`fixnum`, `simple-string` …) |
| `class` | 52 | system classes and other classes |
| `condition` | 37 | condition types |
| `restart` | 12 | the standard restart names |
| `type-specifier` | 113 | re-exports `type`, `class`, `struct`, `condition`, plus the 8 compound-only names (`and`, `eql`, `member`, `mod`, `not`, `or`, `satisfies`, `values`) |
| `boolean` | 2 | `t`, `nil` |
| `symbol` | 17 | documentation types and other marker symbols (`function`, `variable`, `setf`, `structure`, `type`, `method-combination`, `otherwise` …) |
| `constant/fixnum`, `constant/integer`, `constant/float`, `constant/list` | 3, 5, 35, 8 | constants, grouped by the type of their value |

**B. Empty "user" packages:** `compiler-macro`, `symbol-macro`,
`reader-macro`, `modify-macro` and `fexpr`. They have no exports. Standard CL
defines no named compiler macros, symbol macros or modify macros, so these
are where a definer would intern user definitions.

**C. Type shells: they re-export only the 7 generic-interface names.** There
are 32 of them:

- `environment`, `binding`, `reader`, `evaluator`, `compiler`, `package`,
  `object`, `structure`
- `number`, `fixnum`, `integer`, `float`, `real-number`, `rational-number`,
  `complex-number`
- `character`, `cons-cells`, `sequence`, `array`, `vector`, `string`, `list`,
  `association-list`, `property-list`, `hash-table`
- `pathname`, `file`, `stream`, `printer`, `format-string`

They have no code and no type-specific exports.

### 2.2 Definers

The definer classes live in `definition-forms/`. Each one is a class with
`available-definer-options`, `initialize-definer` and `expand-definer`
methods. Each table below lists one file's definers.

**`functions.lisp`**

| Definer | Expands to |
|---|---|
| `function-definer` | `defun` |
| `macro-definer` | `defmacro` |
| `compiler-macro-definer` | `define-compiler-macro` |
| `method-definer` | `defmethod` |
| `generic-definer` | `defgeneric` |
| `type-definer` | `deftype` |
| `print-object-definer` | `defmethod print-object` |
| `setf-definer` | the long form of `defsetf` only |

**`bindings.lisp`**

| Definer | Expands to |
|---|---|
| `variable-definer` | the abstract base |
| `constant-definer` | `defconstant`, re-evaluating an equal value safely |
| `load-time-constant-definer` | a symbol macro over `load-time-value` |
| `special-variable-definer` | `defvar`, then `makunbound` and `setf`. So it always sets the value, as `defparameter` does, and a plain `defvar` that keeps an existing value isn't possible. |
| `symbol-macro-definer` | `define-symbol-macro` |

**`object-system.lisp`**

| Definer | Expands to |
|---|---|
| `class-definer` | `defclass` |
| `condition-definer` | `define-condition` |
| `struct-definer` | `defstruct` |

**`macros.lisp` is empty.** The README notes that the macro definers sit in
`functions.lisp` instead.

**Elsewhere:**

| Definer | Expands to |
|---|---|
| `def:fexpr`, in `canonical-forms.lisp` | a macro and an `APPLY-` function |
| `def:print-object-method` | the macro form of the print-object definer |
| `keyword-definer` and the abstract `definer`, in `definer.lisp` | no expansion |

**There is no user-facing macro for any built-in definer.** `def:definer`
makes a `DEF` macro for a new definer, but nothing calls `function-definer`
and the rest except `expand-definer` itself.

## 3. The ANSI standard against what exists

The checks in this section ran on SBCL 2.6.11 with a Lisp script
(`baphomet-coverage.lisp`, kept in the maintenance workspace, not in this repo). Section 6
says which lists were checked against the HyperSpec.

### 3.1 Standardized atomic type specifiers (Figure 4-2, 97 names)

**26 have a type-package of their own.** 21 share the type's name:

- `array`, `character`, `class`, `condition`, `fixnum`, `float`, `function`
- `generic-function`, `hash-table`, `integer`, `list`, `method`, `number`,
  `package`
- `pathname`, `restart`, `sequence`, `stream`, `string`, `symbol`, `vector`

Five more have a type-package under another name:

| Type | Type-package |
|---|---|
| `real` | `real-number` |
| `rational` | `rational-number` |
| `complex` | `complex-number` |
| `cons` | `cons-cells` |
| `structure-object` | `structure` |

**71 appear only as an export of a kind package** (`type`, `class`,
`condition`, `type-specifier`). They have no type-package of their own. By
group:

- **Numbers:** `bignum`, `ratio`, `short-float`, `single-float`,
  `double-float`, `long-float`, `signed-byte`, `unsigned-byte`, `bit`,
  `random-state`.
- **Characters:** `base-char`, `extended-char`, `standard-char`.
- **Arrays and strings:** `simple-array`, `simple-vector`, `bit-vector`,
  `simple-bit-vector`, `base-string`, `simple-string`, `simple-base-string`.
- **Conses and lists:** `atom`, `null`.
- **Symbols:** `keyword`.
- **Functions and the object system:** `compiled-function`,
  `standard-generic-function`, `standard-method`, `method-combination`,
  `standard-object`, `standard-class`, `built-in-class`, `structure-class`.
- **Streams:** `broadcast-stream`, `concatenated-stream`, `echo-stream`,
  `file-stream`, `string-stream`, `synonym-stream`, `two-way-stream`.
- **Paths, readtables and the rest:** `logical-pathname`, `readtable`,
  and `t` and `nil` (in `boolean`).
- **Conditions (29):**
  - `arithmetic-error`, `cell-error`, `control-error`, `division-by-zero`,
    `end-of-file`, `error`, `file-error`
  - `floating-point-inexact`, `floating-point-invalid-operation`,
    `floating-point-overflow`, `floating-point-underflow`
  - `package-error`, `parse-error`, `print-not-readable`, `program-error`,
    `reader-error`, `serious-condition`
  - `simple-condition`, `simple-error`, `simple-type-error`, `simple-warning`
  - `storage-condition`, `stream-error`, `style-warning`, `type-error`
  - `unbound-slot`, `unbound-variable`, `undefined-function`, `warning`

Of the 97, 75 are the classes in Figure 4-8. The other 22 are types but not
classes. They include `atom`, `bignum`, `bit`, `fixnum`, `keyword`, the float
subtypes and the `simple-` and `base-` array types.

### 3.2 Compound type specifiers

The 8 compound-only names (Figure 4-4) are already exported by
`type-specifier`. Your 2022 comment there says how compound specifiers are
covered: by naming their operators, not by a type-package for each compound
specifier. This plan follows that comment.

### 3.3 CL symbols that no type-package exports: 76 of 978

These are the groups commit 5bf8596 named:

- **50 special variables.** These include the REPL shortcuts `**`, `***`,
  `++`, `+++`, `//` and `///`. `*`, `+`, `-` and `/` are exported, but only
  as functions.
  - Printer: `*print-…*` (16).
  - Reader: `*read-…*`, `*readtable*`.
  - Streams: `*standard-input*`, `*standard-output*`, `*error-output*`,
    `*trace-output*`, `*query-io*`, `*debug-io*`, `*terminal-io*`.
  - Compiler and loader: `*compile-…*` and `*load-…*`.
  - Others: `*package*`, `*features*`, `*modules*`, `*gensym-counter*`,
    `*random-state*`, `*break-on-signals*`, `*debugger-hook*`,
    `*macroexpand-hook*`, `*default-pathname-defaults*`.
- **16 `boole-…` constants.**
- **8 lambda-list keywords:** `&allow-other-keys`, `&aux`, `&body`,
  `&environment`, `&key`, `&optional`, `&rest`, `&whole`.
- **2 marker symbols:**
  - `compiler-macro`: a documentation type.
  - `standard`: the default method combination's name.

### 3.4 Defining forms

All 18 standard `def…` macros, each with what defines it today:

| Form | Definer today |
|---|---|
| `defun` | `function-definer` |
| `defmacro` | `macro-definer` |
| `define-compiler-macro` | `compiler-macro-definer` |
| `defgeneric` | `generic-definer` |
| `defmethod` | `method-definer` (and `print-object-definer`) |
| `deftype` | `type-definer` |
| `defsetf` | `setf-definer`, long form only. **Gap:** the short form `(defsetf access-fn update-fn)` |
| `defconstant` | `constant-definer` |
| `defvar` | **gap:** `special-variable-definer` always sets the value |
| `defparameter` | `special-variable-definer` (in effect) |
| `define-symbol-macro` | `symbol-macro-definer` |
| `defclass` | `class-definer` |
| `define-condition` | `condition-definer` |
| `defstruct` | `struct-definer` |
| `defpackage` | **gap** |
| `define-modify-macro` | **gap** (its type-package exists, empty) |
| `define-setf-expander` | **gap** |
| `define-method-combination` | **gap**, short and long forms |

Other standard ways to define things that have no definer:

- **Global declarations:** `declaim` (Figure 3-8 lists it as a defining
  macro) and `proclaim`.
- **Reader macros:** `set-macro-character`, `make-dispatch-macro-character`
  and `set-dispatch-macro-character`. The `reader-macro` type-package exists,
  empty.
- **Pretty-printer dispatch:** `set-pprint-dispatch`.
- **Setf of a definition:** `(setf fdefinition)`, `(setf macro-function)`,
  `(setf compiler-macro-function)` and `(setf find-class)`. Also
  `ensure-generic-function`.
- **Local definitions:** `flet`, `labels`, `macrolet` and `symbol-macrolet`.
  These aren't top-level definitions.

**Totals:**

- 5 standard defining macros have no definer at all: `defpackage`,
  `define-modify-macro`, `define-setf-expander`, `define-method-combination`
  and `declaim`.
- 2 are covered only in part: `defvar`, and the short form of `defsetf`.
- 18 definers have no user-facing macro.

## 4. Proposed files

These follow the two folders' conventions. In `type-packages/`, a file is
named after its package without the `common-lisp/` prefix and starts with
`(in-package :common-lisp/<name>)`. In `definition-forms/`, a file groups
definers by area, and each definer is a `<name>-definer` class with the
three protocol methods.

### 4.1 definition-forms/

| File | New or moved definers | Expands to |
|---|---|---|
| `macros.lisp` (now empty) | move `macro-definer` and `compiler-macro-definer` here from `functions.lisp`; add `modify-macro-definer`, `setf-expander-definer` | `defmacro`, `define-compiler-macro`, `define-modify-macro`, `define-setf-expander` |
| `functions.lisp` | `setf-definer` gains the short `defsetf` form; `fexpr-definer` moves here from `canonical-forms.lisp`, with `def:fexpr` becoming its macro | `defsetf` (both forms) |
| `bindings.lisp` | `special-variable-definer` becomes `defvar`-style (keeps an existing value, D5); new `parameter-definer` for `defparameter` | `defvar`, `defparameter` |
| `object-system.lisp` | `method-combination-definer` | `define-method-combination`, short and long |
| `packages.lisp` (new) | `package-definer`, expanding to `uiop:define-package` (D6) | `defpackage` |
| `declarations.lisp` (new) | `declamation-definer` | `declaim` |
| `readers.lisp` (new) | `reader-macro-definer`, `dispatch-macro-definer` | `set-macro-character`, `set-dispatch-macro-character`, interning into `common-lisp/reader-macro` |
| `printers.lisp` (new, optional) | `pprint-dispatch-definer` | `set-pprint-dispatch` |
| `local-definitions.lisp` (new, phase 7) | `macrolet-definer`, `symbol-macrolet-definer` (D7) | `macrolet`, `symbol-macrolet`, wrapping a body of top-level forms |

That makes 8 to 9 new definer classes, 1 split and 2 moves, plus the user
entry point (decision D1). Phase 7 adds the 2 local-definition definers.

### 4.2 type-packages/

The new packages are these. The packages for types are named by layout
(d) of decision D4 and listed here by their flat `cl/<type>` names; their
full names are in [`type-package-names.md`](type-package-names.md). The other packages keep
the slash hierarchy you already use (`constant/float`,
`declaration/optimize/quality`).

- **Symbols that are still unexported (3.3):**
  - `special-variable`, with sub-packages by area: `special-variable/printer`,
    `/reader`, `/stream`, `/compiler`, `/system`, re-exported up.
  - `repl-variable`, for the 9 REPL shortcuts.
  - `constant/boole`, for the 16 `boole-…` constants (their values are
    integers, so `constant/integer` re-exports it).
  - `lambda-list-keyword`. `constant/list` already exports
    `lambda-list-keywords`.
  - `compiler-macro` and `standard` added to `common-lisp/symbol`.
  - With these, all 978 CL symbols are exported by some type-package.
- **Types with no type-package yet (3.1):** one type-package for each,
  re-exported upward as your float comment asks.
  - **Numbers:** `cl/short-float`, `cl/single-float`, `cl/double-float`,
    `cl/long-float`, with `constant/float` split the same way. Also
    `cl/bignum`, `cl/signed-byte`, `cl/unsigned-byte`, `cl/bit`, `cl/ratio`
    and `cl/random-state`.
  - **Characters:** `cl/base-char`, `cl/extended-char`, `cl/standard-char`.
  - **Arrays:** `cl/simple-array`, `cl/simple-vector`, `cl/bit-vector`,
    `cl/simple-bit-vector`, `cl/base-string`, `cl/simple-string`,
    `cl/simple-base-string`.
  - **Lists:** `cl/null`, `cl/atom`.
  - **Symbols:** `cl/keyword`.
  - **Functions and the object system:** `cl/compiled-function`,
    `cl/standard-generic-function`, `cl/standard-method`,
    `cl/method-combination`, `cl/standard-object`, `cl/standard-class`,
    `cl/built-in-class`, `cl/structure-class`.
  - **Streams:** one type-package for each of the 7 stream classes.
  - **Others:** `cl/logical-pathname`, `cl/readtable`.
  - **Conditions:** the 29 condition types below `condition`, nested as
    layout (d) gives.
  - About 71 packages in all. Each one, like every existing type-package,
    gets a type descriptor (decision D2).
- **A file for each type-package:** `type-packages/<name>.lisp` holds that
  type's package definition, its descriptor and its methods of the generic
  interface (decisions D2 and D3). That is about 130 files: the 57 existing
  type-packages, moved out of `packages.lisp`, and about 71 new ones.
  `packages.lisp` keeps only the `baphomet` and `def` packages.

## 5. Phases, with rough sizes

Sizes count new or changed definers, packages and files, with their tests
and API docs. They are rough. For comparison, PR 1 changed about 30 files.

| Phase | Covers | Rough size | Needs first |
|---|---|---|---|
| 1. Entry point | a `DEF` macro for every built-in definer (`def:function`, `def:class` …, decided in D1); `fexpr-definer` moved | 18 macros; about 6 files | none |
| 2. Definers | the 8 to 9 new definers in 4.1, the `defvar`/`defparameter` split, the short `defsetf` | about 10 files, 25 to 35 tests | D5 and D6 (decided) |
| 3. Symbol coverage | the 76 unexported CL symbols (3.3), and a test that every CL symbol is exported somewhere | the files in `type-packages/` plus tests; small | D3 (decided) |
| 4. Type hierarchy | the 57 existing type-packages moved to their own files, about 71 new type-packages (3.1), with up-exports and the float split | about 130 files, loaded in subtype order; large | D3 and D4 (decided) |
| 5. Generic interface | the `type-packages/<name>.lisp` files with methods | largest; can be split by group (numbers, sequences, streams, conditions, object system) into 4 or 5 PRs | the meanings of `collapse`, `invoke` and `initialize` (D2) |
| 6. LispWorks | build and run the tests on LispWorks 8.1 (and CCL if you want) | small for me to prepare; you run it, since I can't run LispWorks here | none |
| 7. Local definitions | wrapping definers for `macrolet` and `symbol-macrolet`, whose bodies stay top-level forms | small: 1 new file, 2 definers and their `DEF` macros, about 8 to 12 tests | D7 (decided) |
| 8. Black Brane categories (v0.4 or later) | type-packages and definers for primitives, namespaces, interfaces, categories, domains, models, analogues, metamachines and machines, as future support for open-blackfire | not sized; designed when that work starts | D7 (decided); their own design |

Phases 1 to 3 can be one PR each, and each is useful on its own. 4 and 5 are
the bulk of the work. On the daily-run pace, phases 1 to 3 fit in three
runs; 4 and 5 would take another 5 to 8.

## 6. Decisions for you

- **D1. How users call the built-in definers. Decided 2026-12-13: one macro
  per definer.** Colin chose `def:function`, `def:class` and so on, one `DEF`
  macro for each built-in definer, as the original DEF exports intended. The
  `DEF` package shadows the CL names it needs (`function`, `class`, `method`
  and the rest), so it is always written with its `def:` prefix and isn't
  `:use`d beside `common-lisp`. The generic DEMACS-style macro is not planned.
- **D2. What a type-package's file holds. Decided 2026-12-13: the generic
  interface takes the type-package first.** Colin: "I think I intended to
  pass the type-package in this case, so it could use the type's object
  class as needed correctly within the package-as-type formalism."
  - Each generic function takes the type-package as its first argument:
    `(new :cl/list :initial-contents '(1 2 3))`, `(instancep :cl/fixnum x)`.
    The initarg name is only an illustration. Each type's file,
    `type-packages/<name>.lisp`, holds that type's methods, specialized with
    `(eql (find-package :common-lisp/<name>))`. Checked on SBCL 2.6.11: a
    method specialized that way is chosen for the package object, whichever
    nickname found it.
  - Callers pass a package designator such as `:cl/list`, so each generic
    function needs one default method, on `string` and `symbol`, that finds
    the package and calls again with the package object.
  - **Every type-package carries its own type descriptor, defined by
    BAPHOMET.** This covers all 97 standard types, the existing type-packages
    and every type-package a definer makes.
    - The descriptor is an instance of one BAPHOMET class, made when the
      type-package is defined.
    - It records the type specifier, the supertype packages, and the
      implementation's own class where there is one.
    - The methods in `type-packages/<name>.lisp` work through it.
  - **The same handling for every type.** No type is handled differently
    because the standard, or one implementation, does or doesn't give it a
    class. Behaviour is the same on every implementation because the
    formalism defines it.
    - This replaces the earlier rule, which used the class for the 75
      classes of Figure 4-8 and the type specifier for the other 22.
    - For the record: SBCL 2.6.11 gives 10 of those 22 a class of its own,
      which section 4.3.7 of the standard allows. A BAPHOMET descriptor makes
      that difference irrelevant.
  - **No lookup table for type names.** The descriptor names the type its
    package stands for, so `real-number` knows it stands for `real` and
    `cons-cells` for `cons`.
  - **Cost: a descriptor describes the type; it isn't the class of the
    type's values.** Common Lisp can't make the integer `3` an instance of a
    new class, so three things follow:
    - `(class-of 3)` stays the implementation's class.
    - A user's own method can specialize on a type-package, but not on a
      value's BAPHOMET class.
    - `new` and `copy` still call the native constructors underneath.

    The same holds for any other way of giving all 97 types a BAPHOMET
    class. I can't see a way around it inside portable Common Lisp.
  - Still open: what `collapse` and `invoke` mean, and what `initialize`
    does for types that have no instances to change (numbers, characters).
    Phase 5 needs these.
  - **`collapse` and `invoke` stay in the interface as placeholders for
    now.** Colin decided this on 2026-12-13. He'll try to remember what he
    originally meant them to do. Nothing in baphomet, DEMACS, CL-DEF or
    DEFINER defines them; all four histories were searched on 2026-12-13.
    Until he decides, no type-package gets methods for them.
  - **What the interface models.** Colin, 2026-12-13: "I think that's what
    I was doing, lifting the whole type system to the same instance protocol
    as CLOS and the MOP, to tie CL's existing type model back to strong
    typing."
    - **Evidence:** six of the seven generic functions take
      `(instance &rest args &key &allow-other-keys)`. That is the lambda
      list of `initialize-instance` and `reinitialize-instance`, down to the
      parameter name (checked on SBCL 2.6.11). `make-instance` takes
      `(class &rest initargs &key &allow-other-keys)`.
    - **Why it matters:** every class names a type, but many types have no
      class (`fixnum` in the standard, `(integer 0 5)`, `satisfies`). The
      type-package, with its descriptor, plays the part of the class
      metaobject for every type.
  - **Proposed, not decided: what each generic function corresponds to.**
    - `instancep`: `typep`.
    - `new`: `make-instance`.
    - `initialize`: `initialize-instance` and `shared-initialize`.
    - `redefine`: **decided 2026-12-13, Colin: "Change the type".** It
      redefines the type itself, as the MOP redefines a class
      (`reinitialize-instance` on the class metaobject, with existing
      instances brought up to date by `update-instance-for-redefined-class`).
      Standard types such as `fixnum` and `cons` can't be redefined, so it
      only has methods for types that a definer makes.
    - `copy`: one generic copy for every type, in place of `copy-list`,
      `copy-seq`, `copy-structure` and the rest.
    - `collapse` and `invoke`: placeholders, as above. The likeliest
      readings are a per-type fold and evaluation in an environment.
  - **Lambda lists that follow CLOS: decided 2026-12-13, Colin: "I think so,
    yes."** The current lambda lists don't fit the type-package-first calls:
    on SBCL, `(new :cl/list 1 2 3)` signals "odd number of &KEY arguments",
    and `instancep` takes one argument. Following CLOS:
    - `new`: `(type-package &rest initargs &key &allow-other-keys)`.
    - `instancep`: `(type-package object)`.
    - `copy`, `initialize`, `collapse`, `invoke`:
      `(type-package instance &rest args &key &allow-other-keys)`.
    - `redefine`: `(type-package &rest args &key &allow-other-keys)`, since
      it redefines the type (decided above).
- **D3. Where `define-package` forms live. Decided 2026-12-13, Colin: "Its
  own file".** Each type-package's definition moves into its own
  `type-packages/<name>.lisp`, beside its descriptor and methods. Today all
  57 are in `packages.lisp`.
  - The cost is load order: a package that re-exports another has to load
    after it, so the system needs per-file dependencies that follow the
    subtype relation.
- **D4. How the numeric tower, the conditions and the streams are laid
  out. Decided 2026-12-13, Colin: "Use (d) as drafted".** This is
  BAPHOMET's choice, not the standard's. The full name of every standard
  type under (d) is in [`type-package-names.md`](type-package-names.md).
  - (a) **Nest along the subtype relation, re-exporting up,** as your float
    comment says. Following the standard's full condition hierarchy, that
    gives names five levels deep, such as
    `condition/serious-condition/error/arithmetic-error/division-by-zero`.
  - (b) **Group by BAPHOMET's own areas, in two levels or fewer.** For
    example `condition/arithmetic/division-by-zero`, `condition/stream/…`,
    `condition/file/…`, and `stream/string-stream`.
  - (c) **Flat.**
  - (d) **Nest along the subtype relation, and join supertypes with `+`
    where a type has more than one** (Colin's proposal, 2026-12-13), with a
    flat `cl/<name>` nickname on every type-package. **Chosen.**
    - **Rule as drafted:** a type with one direct supertype nests under it.
      A type with several takes its first supertype's name, swaps that
      name's last segment for all its direct supertypes joined with `+` in
      local precedence order (the order its descriptor lists them), and
      adds its own name. The joined segment is only part of a name, not a
      package, so it adds no new types.
    - **Standard classes it applies to:** 7 of the 75 classes in CLHS
      Figure 4-8. Their direct supertypes and order follow from each class's
      Class Precedence List in the CLHS (checked 2026-12-13). SBCL 2.6.11
      gives the same order for the 6 it lists; SBCL gives `class` and
      `generic-function` extra superclasses that the CLHS doesn't have.
      - `null`: `common-lisp/symbol+list/null`
      - `vector`: `common-lisp/array+sequence/vector`
      - `reader-error`: `common-lisp/condition/serious-condition/error/parse-error+stream-error/reader-error`
      - `simple-error`: `common-lisp/condition/simple-condition+error/simple-error`
      - `simple-type-error`: `common-lisp/condition/simple-condition+type-error/simple-type-error`
      - `simple-warning`: `common-lisp/condition/simple-condition+warning/simple-warning`
      - `standard-method`: `common-lisp/method+standard-object/standard-method`
        (the CLHS lists `method`'s precedence list as only `method, t`, so
        `standard-object` is a second direct supertype)
    - **Standard types that aren't classes but have two supertypes:** the
      CLHS gives these a Supertypes list, not a class, so the descriptor
      chooses the direct supertypes. Drafted in the order their CLHS
      Supertypes lists give:
      - `simple-vector`: `common-lisp/array+sequence/vector+simple-array/simple-vector`
      - `simple-string`: `common-lisp/array+sequence/vector/string+simple-array/simple-string`
      - `simple-bit-vector`: `common-lisp/array+sequence/vector/bit-vector+simple-array/simple-bit-vector`
      - `simple-base-string`: `common-lisp/array+sequence/vector/string/base-string+simple-string/simple-base-string`
    - **Reader:** checked against CLHS 2.3.1.1 (a potential number needs at
      least one digit, and no two adjacent letters can be number markers),
      Figure 2-8 (`+` is alphabetic and a plus sign) and 2.3.5 (a package
      prefix must not have number syntax). None of these names is a
      potential number, and all of them read as package prefixes on SBCL.
    - **Re-exports:** each direct supertype's package re-exports the type's
      package, so every re-export is a direct-supertype claim (section 8).
    - **Types that aren't classes** (`fixnum`, `bit`, `signed-byte` …) have
      no direct supertypes in the standard. The descriptor chooses them. The
      default is the lowest entries of the type's CLHS Supertypes list, so
      `bit` goes under `unsigned-byte` only, because the CLHS doesn't list
      `fixnum` among `bit`'s supertypes.
    - **Renames:** nesting gives most existing type-packages a new full
      name, not only `vector`. For example `common-lisp/list` becomes
      `common-lisp/sequence/list` and `common-lisp/integer` becomes
      `common-lisp/number/real/rational/integer`. Every old name stays as a
      nickname, so existing code still reads.
    - **Segments use the standard's type names** (`real`, `cons`), because a
      joined segment has to name types. BAPHOMET's existing names
      (`real-number`, `cons-cells` …) stay as nicknames.
    - **Function and method:** `common-lisp/function` and
      `common-lisp/method` already name the funcallable packages, which
      export operators, and `cl/generic-function` is one of their
      nicknames. The types `function`, `generic-function` and `method` take
      those same names. D8 settles it: those packages already are the
      type-packages. The naming still to confirm is under D8.
    - Section 4.2 lists the new type-packages by their flat names.
  - Whatever the layout, one package should re-export another only where the
    second's type is a subtype of the first's (section 8). Under (b), a group
    such as `condition/arithmetic` needs its own descriptor naming the group's
    type.
- **D5. `defvar` semantics. Decided 2026-12-13, Colin: "Make it
  defvar-style".** `special-variable-definer` expands to plain `defvar`, so
  it keeps an existing value and no longer calls `makunbound`.
  - **Who it affects:** anyone who relied on a reload resetting the value.
    The changelog says so, and says to use the `defparameter` definer
    instead.
  - **`defparameter` still needs a definer:** the plan covers every
    standard defining form, and D1 gives each definer its own macro, so
    phase 2 adds `parameter-definer`. It also gives existing users the old
    reset behaviour back.
  - **Version:** this changes what an existing definer does, so it is a
    breaking change. SemVer 2.0.0 item 4: "Major version zero (0.y.z) is
    for initial development. Anything MAY change at any time." The spec's
    FAQ says to "increment the minor version for each subsequent release"
    while in 0.y.z, so the phase 2 PR would go from 0.2.0 to 0.3.0. After
    1.0.0, item 8 says the major version "MUST be incremented if any
    backward incompatible changes are introduced to the public API".
    (Checked against semver.org on 2026-12-13.)
- **D6. What `package-definer` expands to. Decided 2026-12-13, Colin:
  "uiop:define-package".** `package-definer` expands to
  `uiop:define-package`.
  - **Why:** BAPHOMET's own packages already use it, and its `:reexport`
    option is what a user's type-package needs under layout (D4) to
    re-export itself up to its supertypes.
  - **Dependency:** the expansion names UIOP. UIOP ships with ASDF, which
    already loads BAPHOMET, so this adds no new dependency.
  - **Coverage:** `uiop:define-package` accepts every standard `defpackage`
    option except `:size`, which it rejects as unrecognized (checked on
    SBCL 2.6.11 with ASDF 3.3.1). `:size` is only a hint, so the definer
    accepts it and drops it, and covers the whole `defpackage` form. It also
    rejects `:local-nicknames`, which is an extension, not standard, so it is
    outside this plan's coverage.
  - **Version:** a new definer only, so no breaking change of its own.
- **D7. Scope.**
  - **Black Brane categories. Decided 2026-12-13, Colin: "include the Black
    Brane categories to the plan for v0.4 or later, as future support for
    open-blackfire".** The nine categories go in phase 8, at v0.4 or later.
    Their design is left until that work starts.
  - **Local definitions. Decided 2026-12-13, Colin: "Macrolet ones only".**
    Phase 7 adds wrapping definers for `macrolet` and `symbol-macrolet`, as
    plain macros with no FEXPR. `flet` and `labels` are out of scope. Colin
    was "pretty sure" he had meant FEXPRs to give all four forms top-level
    definers. The reasoning that led here:
    - **Evidence in the repo:** none either way. `def:fexpr` came from
      SHRDLU in the 2022 code dump, and nothing in the code, the
      2022 README or the commit history ties it to local definitions.
    - **The problem with FEXPRs here:** a BAPHOMET FEXPR is a macro that
      quotes its arguments and calls a function at run time. A local
      definition is a compile-time lexical binding. A run-time call can't
      add one to its caller's compiled code. `fexpr-eval` captures only
      variables, through `EVAL`, so each call is evaluated afresh and local
      functions and macros aren't captured. Common Lisp's own environment
      objects have dynamic extent (CLHS 3.4.4), so they can't be kept as
      first-class environments the way Kernel's `$vau` does. A FEXPR design
      would need BAPHOMET to build its own first-class environments. That
      is a large design of its own.
    - **What does work, with plain macros:** a definer that wraps a body,
      like `(def:local-macros ((m …)) (def:function f …) …)`. CLHS 3.2.3.1
      processes the bodies of `macrolet` and `symbol-macrolet` as top-level
      forms, so definitions inside stay top-level. The bodies of `flet` and
      `labels` are not processed as top-level, so a `def:function` inside
      them defines a closure and loses compile-time effects.
    - **Version:** two new definers only, so a minor bump under SemVer
      (see D5).
- **D8. Duplicates.** `common-lisp/method` exports the same 24 names as
  `common-lisp/generic-function`. Keep both?
  - **Checked on SBCL 2.6.11:** all 24 names in `common-lisp/generic-function`
    name generic-function objects, and all 544 in `common-lisp/function` name
    functions (none is a macro or special operator), with no overlap. SBCL
    makes 6 of the 544 generic functions (`close`, `stream-element-type`
    and 4 stream predicates),
    but the CLHS calls them functions. So these two operator packages
    already export names of instances of their own types. None of the 24
    names a method: no standard symbol names a method object.
  - **Decided 2026-12-13, Colin:** "I chose to manually implement the
    current operator packages as type-packages in order to bootstrap the
    entire package-as-types convention. You don't have to recreate them, or
    keep the two apart. They just need to be slightly extended with the full
    interface of type-packages." So the operator packages already are
    type-packages. Phase 5 extends each with a descriptor and the
    generic-interface methods, and phase 4 places them in the layout. None
    is recreated or split.
  - **Both stay, as separate type-packages. Colin, 2026-12-13:** "Think
    of these more like in terms of pure CLOS and MOP. We need to keep both
    common-lisp/generic-function and common-lisp/method because they're
    different objects. The type-package for generic-function is for
    interfaces, while the type-package for methods is for composable
    implementations of these interfaces." In CLOS and MOP terms, a generic
    function is the interface, and its methods, combined by its method
    combination, are the parts of its implementation. So the
    `generic-function` type-package's descriptor names the interface
    protocol, and the `method` type-package's descriptor names method
    objects.
  - **`common-lisp/method`'s re-export. Decided 2026-12-13, Colin: "Keep
    it as interfaces".** `common-lisp/method` keeps re-exporting the 24
    names of `common-lisp/generic-function`, as the interfaces its methods
    implement. This is an interface export, not a subtype claim, and it is
    the one listed exception to section 8, item 4.
  - **Still open, for Colin:**
    - **Names under layout (d): unchanged by this answer.** `function` and
      `method` have `t` as their only direct supertype, so their names stay
      as they are. `generic-function` has `function` as its direct
      supertype (CLHS precedence list: `generic-function`, `function`,
      `t`), so (d) renames its package to
      `common-lisp/function/generic-function`. The old name stays as a
      nickname, and `common-lisp/function` re-exports its 24 names. That is
      D4's rename rule, already decided.
    - **Operator packages with no standard type:** 10 of them
      (`special-operator`, `accessor-function`, `local-function`,
      `macro-function`, `local-macro`, `compiler-macro`, `symbol-macro`,
      `reader-macro`, `modify-macro`, `fexpr`) name kinds of operator that
      are not standard types. Each descriptor needs a type to name. By the
      principle, BAPHOMET's formalism decides what that type is.

## 7. What I checked, and what I couldn't

**Checked against the HyperSpec** (lispworks.com, read through a web reader
that summarises pages, so a missed name is possible):

- Figure 4-2: 97 names.
- Figure 4-3.
- Figure 4-4: 8 names.
- Figure 4-8: 75 classes.
- Figure 3-8: the defining macros that affect the compile-time environment
  (14 names).
- Section 1.9: the COMMON-LISP package has 978 external symbols, and all 18
  `def…` macros are among them.

**Checked on SBCL 2.6.11:**

- All 978 CL symbols, and which type-package exports each.
- That each Figure 4-2 name is a type.
- The definer classes and DEF exports listed above.

**Not checked:**

- **`boolean`:** it is a standard type with its own HyperSpec entry, but the
  copy of Figure 4-2 I read doesn't list it. I don't know whether the figure
  truly leaves it out or the reader dropped it. It already has a type-package
  either way.
- **Which Figure 4-8 classes are system classes or built-in classes.** That
  page doesn't say, and the plan doesn't depend on it.
- **The class precedence lists:** checked 2026-12-13 against the HyperSpec
  entry of every class in Figure 4-8 and the Supertypes list of every other
  type in Figure 4-2. The D4 names follow from them.
- **LispWorks:** nothing here has been run on it.
- **Whether the extracted Quicksilver code still exists anywhere.** Only you
  can say. It isn't in any public repo of yours that I could search.

## 8. Where the standard still decides, and why

The principle gives BAPHOMET the modelling. In these five places, following
the standard is still the better choice, because the rest of Common Lisp
depends on it.

1. **Membership.** `instancep` must give the same answer as `typep`. The
   compiler, `declare`, `check-type`, `typecase` and `handler-case` all
   test CL types. A type-package that disagreed with them would let a value
   pass BAPHOMET's test and then fail the compiler's.
2. **Floats the implementation merges.** On SBCL 2.6.11, `long-float` is
   `double-float` and `short-float` is `single-float`: `subtypep` is true
   both ways, and `(type-of 1.0l0)` is `DOUBLE-FLOAT`. BAPHOMET can still
   have four float type-packages, but it can't make their values different.
   `(new :cl/long-float …)` would return a double-float there.
3. **Which handler runs.** `signal`, `error` and `handler-case` dispatch on
   CL's condition classes. The D4 layout can change the names and the
   grouping, but not which handler catches a condition.
4. **Re-exports up the tree.** Re-exporting package B into package A says
   that B's type is a kind of A's. That is only true when B's type is a
   subtype of A's, so every up-export is checked with `subtypep`.
   **Exceptions**, which the check skips and the docs mark as interface
   exports, not subtype claims:
   - `common-lisp/method` re-exports `common-lisp/generic-function`'s 24
     names as the interfaces its methods implement (D8, decided
     2026-12-13, Colin: "Keep it as interfaces").
5. **What the definers expand to.** The definers expand to standard forms,
   so `defvar` keeping an existing value (D5, decided) and the rules on
   `defconstant` come from the standard. BAPHOMET adds options on top of
   them.

Three things I checked and left as they were, because they are already
BAPHOMET's choices rather than the standard's:

- **The float split** into four type-packages comes from your own comment in
  `packages.lisp`.
- **Compound type specifiers** follow your own comment in `packages.lisp`.
- **Package names** are already BAPHOMET's (`real-number`, `cons-cells`,
  `structure`). Section 4.2 now says so.
