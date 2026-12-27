# Changelog

All notable changes to BAPHOMET are documented in this file. The format is
based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and this
project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.2.1] - 2026-12-14

### Added

- GitHub Actions CI on SBCL, Clozure CL, ECL, ABCL, Clasp and GNU CLISP,
  each from its most recent binary release. Only SBCL decides whether a
  run passes. The README lists each implementation's version and result.

### Fixed

- BAPHOMET loads on ECL. `definer-class` accepts a standard class as a
  superclass, because ECL's `funcallable-standard-object` is one. The old
  `validate-superclass` method specialised on an instance of `definer`,
  so it never applied, and is removed. (#3)
- Type packages leave out a nickname that already names another package.
  On CMUCL and ECL the implementation's compiler package is called
  `COMPILER`, which is also a nickname of `COMMON-LISP/COMPILER`; on
  CMUCL loading failed with a package-lock error. (#3, #7)
- `parse-components` no longer reads a `loop ... on` variable after the
  loop ends, whose value there is up to the implementation. On Clasp, a
  body made only of declarations came back with its last declaration also
  among the forms. (#5)
- The self-tests run on ECL, ABCL, Clasp and GNU CLISP: they read `docs/`
  as UTF-8 through UIOP, compare nicknames as a set and printed objects
  case-insensitively, check only `COMMON-LISP`'s external symbols, and
  accept SUBTYPEP's "can't tell" answer for function types. (#3, #4, #5, #6)

### Removed

- CMUCL from CI. The dependency trivial-types checks type specifiers only
  on SBCL, Clozure CL and ECL, so seven tests fail inside it on CMUCL. (#7)

## [0.2.0] - 2026-12-13

### Removed

These exports named nothing in the code, or re-exported a symbol from
another package. Removing them is a breaking change for code that used
the `def:` or `define:` prefix with them.

- From `DEF`, 107 exports that named nothing: `accessor`, `address`,
  `algorithm`, `alist`, `application`, `assembly`, `attribute`, `binding`,
  `cache`, `category`, `closure`, `collection`, `comparison`,
  `compilation`, `compiler-binding`, `compiler-macro`, `component`,
  `composition`, `constant`, `constructor`, `continuation`, `control`,
  `coroutine`, `decomposition`, `demon-method`,
  `destructuring-lambda-list`, `difference`, `dynamic-binding`,
  `environment`, `evaluation`, `event`, `expansion`, `expression`, `form`,
  `function-binding`, `functor`, `generator`, `getter`, `instance`,
  `instruction`, `label`, `lambda-form`, `lambda-list`, `lexical-binding`,
  `literal`, `loading`, `machine`, `macro-lambda-list`, `match`, `memory`,
  `meta-expr`, `metaclass`, `mexpr`, `mode`, `model`, `modifier`,
  `mu-expr`, `mu-expression`, `mu-form`, `mutation`, `namespace`, `object`,
  `operator`, `ordering`, `ordinary-lambda-list`, `parser`, `pattern`,
  `phi-expr`, `phi-expression`, `phi-form`, `place`, `placeholder`,
  `plist`, `predicate`, `primitive`, `printer`, `program`, `projection`,
  `property`, `pseudoinstruction`, `reader`, `reading`, `reduction`,
  `register`, `relation`, `routine`, `running`, `s-expr`, `s-expression`,
  `sample`, `setter`, `sexpr`, `similarity`, `slot`, `special-operator`,
  `state`, `struct`, `structure`, `subroutine`, `substitution`,
  `symbol-macro`, `template-function`, `transformation`, `type`,
  `type-binding`, `variable`, `writer`.
- From `DEF`, 20 re-exports of other packages' symbols: `array`, `class`,
  `condition`, `cons`, `function`, `generic-function`, `keyword`, `list`,
  `macro-function`, `map`, `method`, `package`, `sequence`, `setf`,
  `signal`, `string`, `symbol` and `vector` from `COMMON-LISP`, and
  `association-list` and `property-list` from `BAPHOMET`.
- The dependencies on `serapeum` (its `dict`, `href` and `@` were imported
  but not used) and `alexandria` (not used; the code BAPHOMET took from it
  is copied in).

### Added

- `BAPHOMET` exports the constructors and accessors of its structures:
  `make-module`, `module-unit`, `module-symspace`; `signature-eval-op`,
  `signature-name`, `signature-typed-lambda-list`,
  `signature-return-type`; `i-name`, `i-module`, `i-signature`,
  `i-implementations`; `make-implementation`, `implementation-assertions`,
  `implementation-interface`, `implementation-machine-code`.
- `BAPHOMET` exports `get-definer` and `*language*`.
- `def:fexpr` takes an optional second parameter, the environment of the
  call, and `BAPHOMET` exports `fexpr-eval`, which evaluates a form with
  the caller's lexical variables that the arguments name in scope. On
  SBCL this loads the `sb-cltl2` contrib.
- A cl-falsify test suite, `baphomet/test`, run by
  `(asdf:test-system :baphomet)`. It replaces the empty Parachute
  scaffolding.
- API documentation for every exported symbol, in `docs/`.
- A project logo for the documentation site, `docs/assets/images/baphomet-logo.svg`,
  with a 192 px PNG that the site shows.

### Changed

- The documentation site in `docs/` uses the Minimal theme for GitHub
  Pages, pinned to its latest release, v0.2.0, in place of the Hacker
  theme.

### Fixed

- `def:definer` compiles and works: it makes the type-package, the definer
  class `<NAME>-DEFINER` (now interned in the current package), its
  methods, and the `DEF` macro, exported with the `e` option. It refuses a
  name that `DEF` inherits, such as `list`, instead of failing on a
  package lock, and it signals an error when the macro has no `:expander`
  clause.
- `get-definer`, which `def:definer` called, is defined; it looks in the
  given package and then in `BAPHOMET`, and never interns.
- The parser module's `keywordize` is defined; `defrule` replaces a rule
  of the same name instead of adding a second one.
- `proper-list`, `property-list` and `association-list` reject dotted and
  circular lists, check a property list's keys and length, and
  `association-list-p` no longer fails on its optional arguments.
- Every slot of `definer` and `definer-class` is `nil` by default, so a
  definer made without every initarg can be printed and inspected.
  `available-definer-options` and `restricted-definer-options` return
  `nil` for a plain `definer`.
- Options whose first element is `nil` are read as extra options only, as
  in `(nil :print-type t)`.
- `combine-option-writers` no longer changes the list of options it is
  given.
- `def:print-object-method` binds `*package*` to the package its
  `:package` option names.
- `class-definer` makes initarg and accessor names that don't depend on
  `*print-case*`; the `w` option uses `:writer-format`; the `a` option
  exports a writer `(setf name)` as `name`; `condition-definer`'s `m`
  option makes the condition with `make-condition`.
- `struct-definer`'s `a` option exports the accessors a `:conc-name` option
  gives.
- `load-time-constant-definer` interns its variable in the package of the
  constant's name, and `symbol-macro-definer` has its own
  `initialize-definer` method.
- The 37 type-packages that re-export `common-lisp/generic-interface` now
  use it, so they export its generic functions instead of new symbols of
  the same names.
- `def:fexpr` names its `apply-<name>` function from the symbol's name, so
  it doesn't depend on `*print-case*`.
- The types of the `module` and `interface` structures' slots match their
  defaults.

## [0.1.0] - 2022-05-01

A code dump from the middle of a rewrite, as of 2022-03-27. It didn't compile
or load, and the documentation was left out because it no longer applied.

- Left out, because they depended on, or were needed by, unreleased Black Brane
  software: the type-categories primitives, environments, namespaces,
  readtables, interfaces, sequences, categories, domains, models, analogues,
  metamachines and machines.
- Some code had moved to the Quicksilver quantum compiler suite, and was to
  return, because the packages-as-types convention needs it here.
- The rewrite had left the code a little disorganized: the macro-definers were
  in `definition-forms/functions.lisp`, the first-class evaluation operators in
  `types.lisp` and `def:fexpr` in `canonical-forms.lisp`; the parser module
  didn't follow the definer syntax; and the packages `BAPHOMET` and `DEF`
  exported symbols that no longer existed.
