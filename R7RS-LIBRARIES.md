# R7RS libraries in laco

laco compiles R7RS-small programs that use `define-library` / `import`,
for the Animula VM (animula-ng).  The target is running SRFIs unchanged:
the SRFI-1 reference suite (chibi-scheme's) compiles and passes as one
program.  There is no `call/cc`, so SRFIs that need first-class
continuations are out of reach; most of the rest should work.

A program is compiled in library mode when it starts with `import` or
contains a `define-library`.  Other programs are compiled exactly as before
(legacy mode).

## Using it

```
laco -L mylibs -o prog.lef prog.scm
```

Library search path, in order: the program's directory, every `-L` /
`--library-path` directory, `LACO_LIBRARY_PATH` (colon separated), then the
`lib/` directory installed next to `laco/library.scm`.  `(foo bar)` is
looked up as `foo/bar.sld`.

Shipped libraries (`laco/lib/`):

| library | contents |
|---|---|
| `(scheme base)` | lists, control, numbers, chars, strings, vectors, bytevectors, `values` / `call-with-values` / `let-values` / `define-values`, `error` / `raise` / `guard` / error objects, `parameterize`, `when` / `unless` / `case` / `do` |
| `(scheme write)` | `display`, `write`, `newline` |
| `(scheme cxr)` | `caar` ... `cddddr` |
| `(scheme case-lambda)` | `case-lambda` |
| `(srfi 1)` | chibi-scheme's SRFI-1 (BSD, `laco/lib/srfi/1/COPYING`), unmodified |
| `(boom learn)` | `define-learn` and the animula-boom online-learning helpers (`learn` category); zero overhead when not imported |

Tests: `make check-r7rs ANIMULA_VM=/path/to/animula-vm` compiles and runs
`tests/r7rs/*.scm` (the SRFI-1 suite, and `base.scm` for the features
below).  `tests/r7rs/lib/chibi/test.sld` is a minimal `(chibi test)` for
running chibi's library tests.

## How it works (`laco/library.scm`)

Libraries are expanded to one flat program before parsing, so the rest of
the compiler sees ordinary top-level definitions.

- Every definition of a library gets the global name `@<lib>/<name>`
  (`@scheme.base/map`); the program's own definitions are `@main/<name>`.
  Imports are environments mapping the visible name to that global, so
  `only`, `except`, `prefix` and `rename` are just environment edits.
- `(laco core)` is built in: core syntax and VM primitives under their
  plain names.  `(scheme base)` imports it and renames the few primitives
  it wraps (`apply` -> `%apply`, ...).
- `syntax-rules` macros are expanded in the environment of their
  definition: identifiers a template introduces resolve where the macro was
  defined (aliases `@@N`), so a library macro can use the library's
  private helpers.  Locals named like a core name are renamed (`name%N`).
- `include`, `include-ci`, `include-library-declarations`, and
  `cond-expand` (in library declarations, at top level and in bodies).
  Features: `r7rs`, `laco`, `animula`, `ratios`, `exact-closed`, and
  `animula-full` or `animula-kernel` by `--tier`.
- Every definition of every imported library is compiled today, used or
  not (see the limits below).

### Inline rules

A library can declare that calls of some of its procedures with a known
argument count are rewritten into VM primitives:

```scheme
(laco-inline
 (+ fold + 0) (- minus - 0) (< chain <)
 (append direct append 2) (string-append direct %string-append 2))
```

Here the first name is the library's procedure and the operator in the
rule is the core primitive.  Kinds: `fold op id` (n-ary to nested binary
calls, `id` for no argument), `minus op id` (as fold, and the one-argument
form is `(op id x)`), `chain op` (comparisons: `(< a b c)` is
`(and (< a b) (< b c))` with each argument evaluated once), `direct op n`
(only a call with exactly n arguments).  A call of another shape, or the
procedure used as a value, gets the library's variadic definition.  This
keeps `(+ a b)` a single instruction while `+` is a real n-ary procedure.

### Rest parameters

`(lambda (a . r) ...)`, `(define (f . r) ...)` and `apply` with any
callable.  The VM folds the extra arguments into a list on entry: a
procedure literal has the rest index in its `opt` field, a closure gets it
from the lef metadata entry `(rest OFF IDX ...)`.

### Multiple values and errors

`values` returns a tagged object (`%values`, VM primitive 199) that
`call-with-values` (primitive 200) spreads into the consumer's arguments.
A single value is the value itself.  `guard` is built on `%guard`
(primitive 201): the body runs as a thunk under a handler frame, and the
clauses are tested on the raised object; with no matching clause it is
raised again.  In the full tier, primitive run-time errors are raised as
error objects (`car: wrong type`), so `guard` catches them.

### Assignment conversion (`laco/assignment.scm`)

Closures capture copies of variables.  A local variable that is assigned
with `set!` and also used inside a nested function (a lambda, the body of a
named `let` or a `do` loop) is kept in a box, a pair whose car holds the
value: references become `(car v)`, assignments `(set-car! v x)`.  Locals
are first renamed uniquely, so the decision is per variable.  Variables
that are never assigned, or only used in the frame that binds them, are
left alone.  Runs in library mode only, after expansion.

## Limits and known gaps

- **No `call/cc`, no `dynamic-wind`, no `raise-continuable`.**  `guard` and
  `with-exception-handler` are escape only.
- **No floats in the kernel tier**; the full tier has single-precision
  reals.  Tests that rely on inexact numbers need exact equivalents (see
  the header of `tests/r7rs/lib/srfi/1/test.sld`).
- **Quoted literals are built afresh each time they are evaluated** and
  are mutable; `(eq? (f) (f))` is `#f` for `(define (f) '(a))`.  R7RS does
  not require an error when a literal is mutated.
- **Legacy mode has no assignment conversion**: `set!` of a variable used
  by a closure fails to compile (or worse) unless the program uses
  `import`.
- **Every library definition is compiled**, used or not (SRFI-1 alone is
  ~100 globals).  Dead global elimination after expansion would cut the
  image size for MCU targets.
- A local function with free variables always becomes a heap closure;
  turning its free variables into parameters (lambda lifting proper) would
  avoid the allocation.
- `define-record-type` is not in `(scheme base)` yet.  `(scheme char)`,
  `(scheme lazy)`, `(scheme inexact)`, `(scheme read)` and the other
  R7RS-small libraries are not written yet; the mechanism is in place.

## Compiler fixes made for this

Running SRFI-1 exposed bugs in the existing passes; most also reproduce on
programs without libraries.  Each has a small reproducer in the commit
history.

- closure-capture-fv: offsets of captured values, named-let frees, nested
  closures copying from the parent's environment instead of the static
  link, pair/vector literals not traversed.
- closure-conversion: branch-local offsets, the flatten rule, `'env` frames,
  free-vars including let-bound variables, top-level `let` substituting a
  call into several places (evaluated more than once), top-level lifted
  continuations.
- lambda-lifting: closures identified by their `kont` field (an anonymous
  id, so the first lifted closure made later ones look lifted), nested
  `letfun`s, collections not traversed, closures bound by `letfun`.
- escape-analysis: a `letfun`-bound function passed as an argument, or with
  free variables, escapes.
- lir: statement values not popped (`letfun`/`letval` bodies, `if` with
  call arms), join points in a function's last branch (`tail-return`).
- normalize / closure-lifting: substituted subtrees shared between places
  (`clone-fresh`).
- parser: dotted formals, `letrec` and internal defines, function-shorthand
  defines in `let` bodies, recursive `quote`, `case` / `do` / `when` /
  `unless`, macro arguments inside quoted templates.
- macro: zero-length ellipsis, dotted patterns.
- codegen: global aliases (`(define reverse! reverse)`).
- The optimize loop iterates globals in a fixed order (it used hash order,
  so results depended on names).
