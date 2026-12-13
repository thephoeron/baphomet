# BAPHOMET API documentation

Extensible definition forms supporting the packages-as-types convention for
Common Lisp.

The API of BAPHOMET, one page per area. Every exported symbol of the
`baphomet` and `def` packages has an entry on one of these pages. Each
entry gives:

- its **kind** (function, generic function, macro, class, type or
  variable);
- its **syntax**: lambda list, forms or slots;
- its **arguments and values**;
- the **conditions it signals**, where there are any;
- an **example**, run against the library.

A self-test checks that every exported symbol has an entry with an
example. Each page's examples run in order in a fresh image with BAPHOMET
loaded, and the values (`=>`) shown are what they gave on SBCL 2.6.11.

| Page | Covers |
|---|---|
| [Types](types.md) | The evaluation operators (`=>`, `->` and the rest), the list types, and the module, signature, interface and implementation structures |
| [Utilities](utilities.md) | List and property-list helpers, and parsing definition bodies |
| [Definers](definers.md) | The definer classes and protocol, and checking definer options |
| [Definition forms](definition-forms.md) | The built-in definers for functions, macros, methods, types, variables, classes, conditions and structures |
| [DEF](def.md) | `def:definer`, `def:fexpr`, `fexpr-eval` and `def:print-object-method` |

Conventions used on every page:

- Symbols are written without a package prefix when they are in
  `baphomet`, and with the `def:` prefix when they are in `def`. Examples
  run in a package that uses `common-lisp` and `baphomet`.
- `baphomet` uses Closer to MOP's `closer-common-lisp`, so expansions show
  `closer-mop:defmethod` and `closer-mop:defgeneric` where they define
  methods and generic functions.
- The type-packages (`common-lisp/function`, `common-lisp/class` and the
  rest), which re-export Common Lisp's symbols by kind, aren't documented
  here symbol by symbol; the symbols are Common Lisp's own, and those of
  `common-lisp/generic-interface` (`instancep`, `new`, `redefine`, `copy`,
  `initialize`, `collapse`, `invoke`) are generic functions with no methods
  yet.

---

BAPHOMET logo, the typed seal, drawn as SVG by Claude (Anthropic) for this project, orchestrated by "the Phoeron" Colin J.E. Lupton.

Copyright &copy; 2008&ndash;2026, the [BAPHOMET Authors](https://github.com/thephoeron/baphomet#authors). Released under the [MIT License](https://github.com/thephoeron/baphomet/blob/main/LICENSE).

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
