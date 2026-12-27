# BAPHOMET

[![Quicklisp](https://quickdocs.org/badge/baphomet.svg)](https://quickdocs.org/baphomet)
[![MIT License](https://img.shields.io/badge/license-MIT-blue.svg)](./LICENSE)

Extensible definition forms supporting packages-as-types convention for Common Lisp.

## About

Using the `BAPHOMET` library requires careful consideration as it may involve
significant rewrites to your code-base. It offers many advantages for writing
Common Lisp software, but demands sacrifice, discipline, and utter devotion in
exchange.

What you gain:

- static-typing syntax for Common Lisp
- extended type model
- consistent definition form syntax
- language-oriented programming support

What you lose:

- the packages-as-namespaces idiom
- clean and tidy interoperability with other Lisp libraries

Definer macros try to do the right thing, but at present the library doesn't
hijack package interning for symbols to force type-validation. That means you
can bypass the provided interface (whether accidentally or intentionally) to
intern symbols in the wrong type-packages, change the value of a symbol to an
invalid type for that package, and all sorts of other madness. However, if you
stick to the interface and follow the packages-as-types convention devoutly,
you shouldn't run into any trouble while I nitpick over the best way to enforce
type-validation on a package basis.

## History

The `BAPHOMET` library began life as a fork of [DEMACS][], went through a few
name changes, took inspiration from [DEFINER][] and [CL-DEF][], then got
hoodwinked into adopting the packages-as-types convention for the Blackfire and
Quicksilver projects.

[DEMACS]: https://github.com/vy/demacs/
[DEFINER]: http://common-lisp.net/project/definer/
[CL-DEF]: http://common-lisp.net/project/cl-def/

## Status

As of version 0.2.0 (December 2026), `BAPHOMET` compiles and loads without
warnings on SBCL, and has a full test suite and API documentation:

- `def:definer` works again: it makes a type-package, a definer class and
  a `DEF` macro for a new kind of definition form. See [DEF](docs/def.md).
- The `BAPHOMET` and `DEF` packages export only what exists. `DEF` now
  exports `definer`, `fexpr` and `print-object-method`, and the definition
  forms that `def:definer` makes with the `e` option.
- The type-packages share the generic functions of
  `common-lisp/generic-interface` rather than making copies of their names.
- The parser module is a small internal registry of rules, not yet part of
  the definer syntax.
- The test suite uses [cl-falsify](https://github.com/thephoeron/cl-falsify):
  run it with `(asdf:test-system :baphomet)`.
- The API is documented in [docs/](docs/README.md).

See [CHANGELOG.md](CHANGELOG.md) for the full list of changes, including
the exports that were removed.

The type-categories listed below are still left out, and the LispWorks
parts of the code haven't been tested since the rewrite.

### 03-27-2022

The present codebase was in the midst of yet another massive rewrite, so the
documentation has been excluded from the present code-dump due to its appalling
inapplicability.

The current code-base doesn't compile and load, but I hope to get it working for
the next Quicklisp release.

I've excluded the following type-categories from this code-dump, because they
depend on or are dependencies for unreleased Black Brane software:

- primitives
- environments
- namespaces
- readtables
- interfaces
- sequences
- categories
- domains
- models
- analogues
- metamachines
- machines

Some code was extracted from `BAPHOMET` and moved to the Quicksilver quantum
compiler suite, but it will be returned to this library because it's needed here
as part of the support for the packages-as-types convention.

Additionally, in the process of this rewrite the code-base got a little
disorganized:

- macro-definers are in `definition-forms/functions.lisp`
- first-class evaluation operators are in `types.lisp`
- `def:fexpr` is in `canonical-forms.lisp`
- the parser module doesn't follow `BAPHOMET` definer syntax
- the `BAPHOMET` and `DEF` packages still export symbols that no longer exist in
  this code-dump

## Support

Version 0.2.1 is tested on SBCL, Clozure CL, ECL, ABCL, Clasp and GNU CLISP
(Linux, x86-64); see below.

### Continuous integration

GitHub Actions runs the test suite on six implementations, each from its
most recent binary release, on Ubuntu 24.04 (x86-64). Only SBCL's result
decides whether a run passes; each of the others shows its own result. GCL
isn't tested, because Quicklisp doesn't support it. Results on 2026-12-14:

| Implementation | Version (where it comes from) | Result |
|---|---|---|
| SBCL | 2.6.11 (sbcl.org binary release) | passes: 69 tests, 1171 trials |
| Clozure CL | 1.14 (GitHub binary release, linuxx8664) | passes: 69 tests, 1171 trials |
| ECL | 21.2.1 (Ubuntu's package `21.2.1+ds-4.1ubuntu2`; ECL publishes no Linux binaries) | passes: 69 tests, 1171 trials |
| ABCL | 1.9.2 (abcl.org binary release, on OpenJDK 17.0.21.1) | passes: 69 tests, 1171 trials |
| Clasp | 3.0.1-432-g90f0ff882 (the Clasp developers' nightly Ubuntu 24.04 package; its releases have no binaries) | passes: 69 tests, 1171 trials |
| GNU CLISP | 2.49.93+ (Ubuntu's package `1:2.49.20210628.gitde01f0f-3.1build3`; CLISP's last release, 2.49, is from 2010) | passes: 69 tests, 1171 trials |

CMUCL isn't supported. BAPHOMET depends on trivial-types, whose
`type-specifier-p` checks type specifiers only on SBCL, Clozure CL and ECL;
elsewhere it recognises only types that have documentation. On CMUCL 21f it
returns false for `t` and `fixnum`, so the seven tests that make signatures,
interfaces and definers fail inside trivial-types. The failure is in the
dependency, so CMUCL was removed from CI.

Version 0.1.0 was built and tested on macOS with the following Lisp implementations:

- LispWorks 8.0.0 (64-bit)
- SBCL 2.2.4
- Clozure-CL 1.12.1
- GNU CLISP 2.49.92
- ECL 21.2.1
- ABCL 1.9.0

## Authors

- @thephoeron (maintainer)
- @vy
- Claude (Anthropic): the 0.2.0 repairs, the cl-falsify test suite, the
  API documentation and the 0.2.1 portability fixes, orchestrated by
  @thephoeron

## License

Copyright &copy; 2008&ndash;2026, the BAPHOMET Authors

Released under the MIT License. See [LICENSE](./LICENSE) for more information.
