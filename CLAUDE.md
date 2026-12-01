# CLAUDE.md — laco compiler

This file is project memory for any Claude/LLM coding agent working in this
repo. It records verified facts and deliberate design decisions accumulated
over previous sessions, so you don't have to re-derive them from scratch or
re-introduce bugs that were already found and fixed. Where something is
marked "unverified," check it against actual source/actual compiler output
before relying on it — do not fill gaps from generic Scheme-compiler
knowledge, this project has specific, non-standard choices made on purpose.

Scope of this file: **laco only** (the compiler). Animula (the target VM)
and Saruman (the JTAG/SWD debugger) are separate subsystems with their own
CLAUDE.md files — don't assume runtime behavior from this file.

---

## 1. What this project is

laco is a commercial Scheme-to-bytecode compiler targeting **Animula**, an
embedded Scheme VM (derived from Marc Feeley's picobit) that runs on
Zephyr/Cortex-M and Linux atop an RTOS. laco uses a **CPS (continuation-
passing style) intermediate representation** with **flat closures** (Appel's
methodology). Output is a `.lef` binary that Animula's runtime executes.

**Strategic context (why this matters for how you write code here):** the
project's bet is that laco's strict, compiler-verifiable language semantics
let AI-generated Scheme code be reliably checked at the language level,
eliminating whole bug classes before runtime. The durable moat is CPS
optimization depth (deep, non-parallelizable expertise) — not hardware
breadth, which is exactly the kind of work AI commoditizes. Concretely this
means: **correctness over elegance, under constraints** is the explicit,
stated engineering philosophy of the project owner (Roy). This is a
commercial compiler, not a showcase of textbook technique. When a design
choice looks less "standard" than you'd expect, assume it was made
deliberately for ROI reasons — don't silently "fix" it toward textbook
correctness without asking.

---

## 2. Pipeline overview (reconstructed across sessions, may still be incomplete)

```
Scheme source
  → normalize            (normalize.scm)
  → CPS conversion        (cps.scm holds core CPS data structures/accessors,
                            not itself a "pass")
  → a sequence of optimization/lowering passes (see below)
  → lir                   (lir.scm — lower-level IR, explicit
                            insr-prelude / insr-closure style records)
  → codegen                (lir.scm → sasm text; purely mechanical, makes
                            no decisions)
  → assembler/sasm         (sasm.scm — sasm → actual bytecode, emit-prelude etc.)
  → LEF binary
```

**Known pass directory listing** (not all individually inspected yet):

```
args-extend, closure-conversion, closure-lifting, const-propagation,
delta-reduction, dce, effect-analysis, escape-analysis, eta-cont,
eta-func, fold-branch, fold-const, func-inline, lambda-lifting,
normalize, primitive-conversion, tco, useless-constant, useless-cont
```

**Debugging technique that has repeatedly worked**: use the per-pass CPS
dump instrumentation already wired into `pass.scm` for systematic
optimization debugging. When actual compiler output disagrees with what
reading the source suggests should happen, **trust the actual output and
work backward** — this has outperformed reasoning about Scheme semantics in
the abstract every time it's been tried in past sessions.

**Tracing "who actually reads this property" across passes**: grepping the
literal property symbol (e.g. `'tail-call`) finds both setters and getters,
but getters are usually wrapped in a named predicate (`is-tail-call?`) — a
second grep for *that name* finds the real consumers, since callers just
write `(is-tail-call? expr)`, not the literal symbol again.

---

## 3. Confirmed facts about specific modules

### 3.1 `closure-conversion.scm` — fixed soundness bug

Top-level `letcont/k` elimination was substituting let-bound variables
directly into use sites **without checking whether that variable is later
mutated (`set!`) in the same body** — unsound. Fixed with a `mutates-var?`
structural scan used as a substitution guard.

### 3.2 `normalize.scm` — same class of bug, fixed

Beta-reduction had the identical unsoundness. Fixed by sharing a single
`any-effect-var?` predicate (extracted into `cps.scm`) as the guard, instead
of a separate ad hoc check.

**Architectural note, not a bug**: `*effect-vars*` is a **global table** by
design. The same source variable appears as multiple distinct id objects
across different points in the CPS tree, so per-node/local caching of
effect information would be wrong. **Do not "optimize" this into a local
cache** — that would reintroduce the class of bug just described.

### 3.3 Placeholder value fix

`*laco/unspecified*` was wrong; corrected to `(gen-constant #f)`, because
`create-constant-object` doesn't support an "unspecified" type. Top-level
temporaries now get `(gen-constant #f)` as their initial value to avoid
forward-reference errors.

### 3.4 R7RS hygiene (`syntax-rules`) — implemented, all tests pass

Known, **deliberate** scope limitations (documented in `CAVEATS.md`, not
bugs to silently fix):
- Literals are matched by spelling, not by binding identity (hygiene is
  incomplete in this one respect).
- No `syntax-case` / mark-wrap mechanism.
- `let-syntax` only protects identifiers that resolve to globals.
- `cfs` substitutions don't propagate `*effect-vars*` registrations the way
  `alpha-renaming` does — a known, accepted inconsistency. Be careful here
  if touching variable-substitution code in the hygiene path.

**Active work in progress**: extending `hygienic-transform` to handle
`define`, including the function-shorthand form `(define (f x) ...)`.

> **Concrete instruction for whoever implements this**: the body scanner
> should follow `parser.scm`'s existing lenient behavior in
> `extract-all-local-defs-from-let-body` — it collects **all** `define`s
> appearing anywhere in a body, regardless of position, rather than
> enforcing strict R7RS ("defines must come first"). This laxness is
> intentional (ROI-driven), matching the project's general policy of only
> paying for spec compliance when it earns its keep. Don't silently tighten
> this to strict R7RS ordering.

### 3.5 `define-record-type` — design finalized

- Pure **compile-time syntax sugar**. There is no runtime record-type
  descriptor (RTD) object at all.
- Field names, accessors, predicates, and type identity are all resolved
  entirely at compile time.
- At the LIR/bytecode level a record is just indexed slot access with
  compile-time-constant indices — semantically identical to `vec-ref`, with
  zero runtime type-tag overhead and no runtime type information.
- This matches Animula's minimal-runtime philosophy on the VM side (see the
  Animula CLAUDE.md for the runtime-side implementation plan — `otype_t`
  tag, `record-ref`/`record-set!` primitives, no bounds checking in release
  builds).

---

### 3.6 R7RS libraries (library mode) — see `R7RS-LIBRARIES.md`

- Programs with `import` / `define-library` go through `laco/library.scm`
  (expansion to one flat program with `@lib/name` globals) and then
  `laco/assignment.scm` (boxes for captured + assigned locals) before the
  parser.  Legacy programs skip both — keep it that way unless asked.
- Acceptance tests: `make check-r7rs ANIMULA_VM=...` (`tests/r7rs/`, the
  SRFI-1 suite must stay at 0 failures) **and** the legacy suite
  (`tests/scm` vs `tests/result`) must stay identical.
- Invariants the code generator now relies on (each was a real bug):
  - in a closure frame, captured values come first; a closure copies a
    variable from its parent closure's environment, never through the
    static link of a frame that may be gone;
  - local offsets count only bindings on the same branch path
    (`current-branch-path` in env.scm);
  - a statement's value is popped unless marked `keep-value`; whether a
    statement leaves a value is `leaves-value?` in lir.scm (letfun/letval:
    their body; `if`: both arms);
  - a subtree substituted into more than one place is copied with
    `clone-fresh` (passes mutate nodes in place);
  - a closure is identified by its own name, not its `kont` field (often an
    anonymous id named `#f`);
  - a `letfun` function that escapes or has free variables is a closure.
- Debugging: `LACO_PASS_DUMP=<global>` (`"#f"` for main) prints the CPS of
  that global after every pass; `LACO_DEBUG` prints a backtrace where a
  compile error was raised.  To find which form breaks, split the program
  into one form per file and bisect ranges (that is how every bug above was
  found); then minimize to a few lines without libraries when possible.

## 4. Cross-pass coupling in the CPS→LIR pipeline (from a specific bug hunt — `closure-1`)

This documents how several passes interact around tail calls and closures,
uncovered while chasing a real bug. It's kept here because it exposed
hidden coupling between passes that isn't obvious from reading any single
file in isolation.

- **`tco.scm`**: tags CPS nodes as `'tail-call` (consumed elsewhere, see
  `lir.scm` below), or registers proper tail recursion via
  `ptc-register!`/`tag-proper-tail-recursion!` (consumed via
  `is-proper-tail-recursion?`). Contains a case matching `(kont-eq? kont f)`
  — "the function being applied IS the enclosing continuation itself" (a
  return, not a real call) — whose tagging line is **currently commented
  out** with a TODO about needing further conditions. **Confirmed**: this
  disabled code is *not* the root cause of the `closure-1` bug below — a
  red herring during that investigation, though possibly still worth
  finishing on its own merits later.
- **`closure-lifting.scm`**: this is where the `closure-1` bug actually
  lived. Its `cl` function, compiling an `app/k` node, has three cases:
  `func` is a literal primitive (skip — no frame needed), we're at
  top-level (skip), or an **else** branch that treats it as "calling some
  procedure" and materializes any closure-literal argument via a fresh
  `new-letcont/k` binding (generating the `(prelude normal N)` + push +
  `call-local` sequence). **Bug**: calling one's own continuation directly
  (`func` is `kont` itself) fell into the generic `else` branch, because
  `(primitive? func)` is false for a variable reference to a continuation.
  **Fixed** by adding an explicit `(kont-eq? kont func)` case, treated like
  the primitive case (no lifting needed — calling your own continuation is
  a return, not a call). Verified correct and stable.
- **`escape-analysis.scm`**: marks whether a lambda escapes its birth scope
  (passed as a non-continuation argument, or returned) vs. staying purely
  local. Its `app/k` handling unconditionally treats `(car args)` as "the
  syn-kont, never escaping" — subtly wrong when `func` itself *is* the
  continuation (there's no separate syn-kont slot in that case, so the real
  argument gets miscategorized). **Diagnosed but not fixed** — the
  `closure-lifting.scm` fix made this moot for the known failing test, but
  the underlying inaccuracy is still there. If you touch this pass for
  another reason, be aware of this latent issue.
- **`lambda-lifting.scm`**: hoists closures with zero free variables
  (`no-free-var?`) to plain top-level `procedure`s, avoiding closure
  allocation. Runs after `normalize` and `closure-conversion`.
- **`cps.scm`**: not a pass — the shared CPS node accessor library.
  `is-tail-call?`/`clean-tail-call!`/`is-proper-tail-recursion?`/
  `kont-eq?`/etc. all live here and are exported for other passes.
- **`lir.scm`**: the **actual consumer** of the `'tail-call` tag. Its
  `cps->lir`, converting an `app/k` node, checks
  `is-proper-tail-recursion?` then `is-tail-call?` and picks
  `*tail-rec*`/`*tail-call*`/`*normal-call*` for the emitted
  `insr-prelude`'s mode. This path (through `codegen.scm`'s pure mechanical
  translation and `sasm.scm`'s `emit-prelude`) is **confirmed fully wired
  and correct** — if `tco.scm` ever sets the tag, it will be honored
  end-to-end.

---

## 5. Codebase history you should know before touching things

There is a **recurring pattern of half-finished, commented-out code** left
over from earlier, abandoned debugging sessions (e.g. `tco.scm`'s disabled
tail-call tag; `closure-lifting.scm`'s disabled `assign/k` special case,
complete with an already-defined-but-unused `is-return?` predicate). None
of it was malicious or obviously wrong at a glance — each required tracing
its consumer to understand why it mattered.

**Rule of thumb**: don't assume commented-out code is dead, and don't
assume an existing function is actually called anywhere. Grep for the real
consumer before deciding a piece of code is safe to remove, "clean up," or
re-enable.

---

## 6. Working conventions for an AI coding agent in this repo

1. Don't fill in gaps with generic "how CPS compilers usually work"
   knowledge. This project has specific, sometimes non-standard choices
   made deliberately (lenient `define` placement, compile-time-only
   records, etc.). Read the actual file before changing it.
2. **Correctness over elegance, always**, and correctness over "more
   spec-compliant" too, unless explicitly asked to tighten compliance.
3. Any change touching variable substitution or CPS-tree rewriting must be
   checked against mutation (`set!`) and effect-variable tracking (§3.1,
   §3.2) — this is the single most-recurring bug class in this codebase.
4. Passes have **hidden coupling** through tags/properties set by one pass
   and read by another (§4). Before modifying a pass, grep every property
   symbol it sets or reads and trace both ends, rather than reasoning about
   the pass file in isolation.
5. Verify with actual test runs and actual CPS/sasm/opt/lir dumps, not pure
   static reasoning about what the code "should" do.
6. Optimization passes should stay as **independent and pluggable** as
   possible — don't introduce implicit cross-pass dependencies unless
   necessary, and document them explicitly (in the style of §4) if you do.
7. If unsure whether some R7RS-spec behavior is worth implementing exactly,
   **ask and evaluate ROI explicitly** rather than defaulting to "more
   spec-compliant is better."
8. Prefer producing complete, ready-to-overwrite files over large
   incremental diffs buried in prose explanation, matching how this project
   is normally reviewed.

---

## 7. Current TODO (laco), roughly in priority order

R7RS follow-ups (details in `R7RS-LIBRARIES.md`, "Limits"): dead global
elimination after library expansion; real lambda lifting of local
functions with free variables (today they become heap closures); the other
R7RS-small libraries; `define-record-type` in `(scheme base)`; more SRFIs
with their chibi tests under `tests/r7rs/`.


1. Finish `hygienic-transform` support for `define` (including the
   function-shorthand form), using the lenient body-scanning strategy from
   §3.4.
2. `define-record-type`: design is finalized (§3.5) — implementation/test
   coverage still needed, and should be coordinated with the Animula-side
   record runtime work (see Animula CLAUDE.md).
3. `escape-analysis.scm`'s syn-kont misclassification when a call target is
   the enclosing continuation (§4) — diagnosed, not fixed, currently
   harmless for known tests but real latent debt.
4. Evaluate whether to finish/re-enable the disabled `(kont-eq? kont f)`
   tagging logic in `tco.scm` (§4) — confirmed not the root cause of any
   known bug, low-priority cleanup candidate.

---

*This file is derived from accumulated project memory across sessions. If
it conflicts with actual source code or current test results, trust the
code and tests, and update this file.*
