# baphomet type-package names under layout (d)

Generated 2026-12-13 by Claude from the CLHS (Figure 4-2's 97 standardized
atomic type specifiers; `t` and `nil` left out). Each type's direct
supertypes are the lowest entries of its CLHS Class Precedence List (for
classes) or Supertypes list (for other types), in the order the CLHS lists
them. A type's descriptor may choose other direct supertypes for types that
aren't classes; these are the defaults. Script:
`d-names.lisp`, run on `clhs-supertypes.txt` (both kept in the maintenance
workspace, not in this repo).

Rule (decision D4, layout (d)): a type with one direct supertype nests under
it. A type with several takes its first supertype's name, swaps that name's
last segment for all its direct supertypes joined with `+`, and adds its own
name. Every type-package also gets the flat nickname `cl/<type>`.

| Type | Full name | Direct supertypes |
|---|---|---|
| `array` | `common-lisp/array` | t |
| `vector` | `common-lisp/array+sequence/vector` | array, sequence |
| `simple-vector` | `common-lisp/array+sequence/vector+simple-array/simple-vector` | vector, simple-array |
| `bit-vector` | `common-lisp/array+sequence/vector/bit-vector` | vector |
| `simple-bit-vector` | `common-lisp/array+sequence/vector/bit-vector+simple-array/simple-bit-vector` | bit-vector, simple-array |
| `string` | `common-lisp/array+sequence/vector/string` | vector |
| `simple-string` | `common-lisp/array+sequence/vector/string+simple-array/simple-string` | string, simple-array |
| `base-string` | `common-lisp/array+sequence/vector/string/base-string` | string |
| `simple-base-string` | `common-lisp/array+sequence/vector/string/base-string+simple-string/simple-base-string` | base-string, simple-string |
| `simple-array` | `common-lisp/array/simple-array` | array |
| `atom` | `common-lisp/atom` | t |
| `character` | `common-lisp/character` | t |
| `base-char` | `common-lisp/character/base-char` | character |
| `standard-char` | `common-lisp/character/base-char/standard-char` | base-char |
| `extended-char` | `common-lisp/character/extended-char` | character |
| `condition` | `common-lisp/condition` | t |
| `serious-condition` | `common-lisp/condition/serious-condition` | condition |
| `error` | `common-lisp/condition/serious-condition/error` | serious-condition |
| `arithmetic-error` | `common-lisp/condition/serious-condition/error/arithmetic-error` | error |
| `division-by-zero` | `common-lisp/condition/serious-condition/error/arithmetic-error/division-by-zero` | arithmetic-error |
| `floating-point-inexact` | `common-lisp/condition/serious-condition/error/arithmetic-error/floating-point-inexact` | arithmetic-error |
| `floating-point-invalid-operation` | `common-lisp/condition/serious-condition/error/arithmetic-error/floating-point-invalid-operation` | arithmetic-error |
| `floating-point-overflow` | `common-lisp/condition/serious-condition/error/arithmetic-error/floating-point-overflow` | arithmetic-error |
| `floating-point-underflow` | `common-lisp/condition/serious-condition/error/arithmetic-error/floating-point-underflow` | arithmetic-error |
| `cell-error` | `common-lisp/condition/serious-condition/error/cell-error` | error |
| `unbound-slot` | `common-lisp/condition/serious-condition/error/cell-error/unbound-slot` | cell-error |
| `unbound-variable` | `common-lisp/condition/serious-condition/error/cell-error/unbound-variable` | cell-error |
| `undefined-function` | `common-lisp/condition/serious-condition/error/cell-error/undefined-function` | cell-error |
| `control-error` | `common-lisp/condition/serious-condition/error/control-error` | error |
| `file-error` | `common-lisp/condition/serious-condition/error/file-error` | error |
| `package-error` | `common-lisp/condition/serious-condition/error/package-error` | error |
| `parse-error` | `common-lisp/condition/serious-condition/error/parse-error` | error |
| `reader-error` | `common-lisp/condition/serious-condition/error/parse-error+stream-error/reader-error` | parse-error, stream-error |
| `print-not-readable` | `common-lisp/condition/serious-condition/error/print-not-readable` | error |
| `program-error` | `common-lisp/condition/serious-condition/error/program-error` | error |
| `stream-error` | `common-lisp/condition/serious-condition/error/stream-error` | error |
| `end-of-file` | `common-lisp/condition/serious-condition/error/stream-error/end-of-file` | stream-error |
| `type-error` | `common-lisp/condition/serious-condition/error/type-error` | error |
| `storage-condition` | `common-lisp/condition/serious-condition/storage-condition` | serious-condition |
| `simple-condition` | `common-lisp/condition/simple-condition` | condition |
| `simple-error` | `common-lisp/condition/simple-condition+error/simple-error` | simple-condition, error |
| `simple-type-error` | `common-lisp/condition/simple-condition+type-error/simple-type-error` | simple-condition, type-error |
| `simple-warning` | `common-lisp/condition/simple-condition+warning/simple-warning` | simple-condition, warning |
| `warning` | `common-lisp/condition/warning` | condition |
| `style-warning` | `common-lisp/condition/warning/style-warning` | warning |
| `function` | `common-lisp/function` | t |
| `compiled-function` | `common-lisp/function/compiled-function` | function |
| `generic-function` | `common-lisp/function/generic-function` | function |
| `standard-generic-function` | `common-lisp/function/generic-function/standard-generic-function` | generic-function |
| `hash-table` | `common-lisp/hash-table` | t |
| `method` | `common-lisp/method` | t |
| `standard-method` | `common-lisp/method+standard-object/standard-method` | method, standard-object |
| `method-combination` | `common-lisp/method-combination` | t |
| `number` | `common-lisp/number` | t |
| `complex` | `common-lisp/number/complex` | number |
| `real` | `common-lisp/number/real` | number |
| `float` | `common-lisp/number/real/float` | real |
| `double-float` | `common-lisp/number/real/float/double-float` | float |
| `long-float` | `common-lisp/number/real/float/long-float` | float |
| `short-float` | `common-lisp/number/real/float/short-float` | float |
| `single-float` | `common-lisp/number/real/float/single-float` | float |
| `rational` | `common-lisp/number/real/rational` | real |
| `integer` | `common-lisp/number/real/rational/integer` | rational |
| `bignum` | `common-lisp/number/real/rational/integer/bignum` | integer |
| `fixnum` | `common-lisp/number/real/rational/integer/fixnum` | integer |
| `signed-byte` | `common-lisp/number/real/rational/integer/signed-byte` | integer |
| `unsigned-byte` | `common-lisp/number/real/rational/integer/signed-byte/unsigned-byte` | signed-byte |
| `bit` | `common-lisp/number/real/rational/integer/signed-byte/unsigned-byte/bit` | unsigned-byte |
| `ratio` | `common-lisp/number/real/rational/ratio` | rational |
| `package` | `common-lisp/package` | t |
| `pathname` | `common-lisp/pathname` | t |
| `logical-pathname` | `common-lisp/pathname/logical-pathname` | pathname |
| `random-state` | `common-lisp/random-state` | t |
| `readtable` | `common-lisp/readtable` | t |
| `restart` | `common-lisp/restart` | t |
| `sequence` | `common-lisp/sequence` | t |
| `list` | `common-lisp/sequence/list` | sequence |
| `cons` | `common-lisp/sequence/list/cons` | list |
| `standard-object` | `common-lisp/standard-object` | t |
| `class` | `common-lisp/standard-object/class` | standard-object |
| `built-in-class` | `common-lisp/standard-object/class/built-in-class` | class |
| `standard-class` | `common-lisp/standard-object/class/standard-class` | class |
| `structure-class` | `common-lisp/standard-object/class/structure-class` | class |
| `stream` | `common-lisp/stream` | t |
| `broadcast-stream` | `common-lisp/stream/broadcast-stream` | stream |
| `concatenated-stream` | `common-lisp/stream/concatenated-stream` | stream |
| `echo-stream` | `common-lisp/stream/echo-stream` | stream |
| `file-stream` | `common-lisp/stream/file-stream` | stream |
| `string-stream` | `common-lisp/stream/string-stream` | stream |
| `synonym-stream` | `common-lisp/stream/synonym-stream` | stream |
| `two-way-stream` | `common-lisp/stream/two-way-stream` | stream |
| `structure-object` | `common-lisp/structure-object` | t |
| `symbol` | `common-lisp/symbol` | t |
| `null` | `common-lisp/symbol+list/null` | symbol, list |
| `keyword` | `common-lisp/symbol/keyword` | symbol |
