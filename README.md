# Laco — Lambda Compiler

Laco is the optimizing Scheme-to-bytecode compiler for **Animula**
(animula-ng), an embedded Scheme VM derived from picobit that runs on Linux
and on Zephyr/Cortex-M.  Laco compiles R7RS-small programs into `.lef`
binaries executed by `animula-vm` in userland or by the `animula_boom`
kernel module.

It is written in Scheme on Guile 3.0 and built with plain GNU Autoconf and
Make — no Automake.

## Pipeline

```
Scheme source
  → normalize
  → CPS conversion (flat closures)
  → CPS optimization passes
  → LIR
  → sasm
  → LEF bytecode
```

The compiler uses a continuation-passing-style IR with flat closures.
Optimization passes live in `laco/pass/` and `laco/lpass/` and are kept
independent and pluggable: each pass reads and writes the CPS/LIR tree and
can be run or dumped on its own.

## Features

- **CPS optimization pipeline** — constant folding and propagation, function
  inlining, dead-code elimination, eta-contraction, lambda lifting, closure
  conversion/lifting, escape and effect analysis, tail-call handling, and a
  separate LIR pass pipeline.
- **R7RS libraries** — programs using `define-library` / `import` are
  expanded into one flat program before parsing.  `(scheme base)`,
  `(scheme cxr)`, `(scheme char)`, `(scheme lazy)`, `(scheme write)`,
  `(scheme inexact)`, `(scheme case-lambda)`, `(srfi 1)`, `(srfi 2)`,
  `(srfi 26)`, `(srfi 133)`, plus `(laco match)` and the animula-boom
  learning/model helpers ship in `laco/lib/`.  See
  [R7RS-LIBRARIES.md](R7RS-LIBRARIES.md).
- **Two tiers** — the default `full` tier and the hardened `kernel` tier
  (`--tier=kernel`, no floating point, display or device I/O).  Libraries
  declare which tiers they support; importing a `full`-only library in a
  kernel build fails at compile time.
- **Macro hygiene** — `syntax-rules` is implemented; the deliberate limits
  are documented in [CAVEATS.md](CAVEATS.md).
- **`define-record-type`** — compile-time sugar only: no runtime type
  descriptor, records are constant-index slot access.
- **Stage output** — dump any intermediate stage instead of compiling.

## Requirements

- Guile **3.0.x** (`guile` and `guild` in `PATH`)
- GNU Make
- Autoconf 2.69+ (only if you regenerate `configure` from `configure.ac`)

## Build

```sh
./configure
make
```

`make` compiles the compiler modules into `obj/` and generates
`scripts/laco`.  To use the build tree without installing:

```sh
./pre-inst-env laco --version
```

## Usage

```sh
laco [options] file.scm
```

By default the output is `<input>.lef`.  To run the output, pass it to the
Animula VM:

```sh
laco hello.scm
animula-vm hello.lef
```

| option | meaning |
|---|---|
| `-o, --output=file` | output filename (default `<input>.lef`) |
| `-t, --output-type=type` | print a compiler stage instead of linking: `ast`, `cps`, `opt`, `lir`, `sasm` |
| `--tier=kernel` | compile for the kernel tier: leave out default definitions that use display or device I/O |
| `-L, --library-path=dir` | extra R7RS library search directory (repeatable; also `LACO_LIBRARY_PATH`) |
| `-v, --version` | print the version |
| `--help` | print usage |

Library search order: the program's directory, every `-L` /
`--library-path` directory, `LACO_LIBRARY_PATH` (colon separated), then the
`lib/` directory installed next to `laco/library.scm`.  `(foo bar)` is looked
up as `foo/bar.sld`.

### Debugging the compiler

- `LACO_PASS_DUMP=<global>` prints the CPS of that top-level definition after
  every pass (`"#f"` selects the main entry).
- `LACO_DEBUG=1` prints a backtrace where a compile error was raised.
- `-t <stage>` dumps a stage to stdout; `-t sasm` shows the assembly input to
  the bytecode emitter.

## Tests

```sh
# legacy suite: compile and run tests/scm on an Animula VM
ANIMULA_VM_PATH=/path/to/dir-with-animula-vm make check

# R7RS suite: SRFI-1 and (scheme base) tests
make check-r7rs ANIMULA_VM=/path/to/animula-vm
```

`ANIMULA_VM_PATH` names the directory containing the `animula-vm` binary.

## Install

```sh
./configure            # defaults to Guile's prefix (/usr on Debian/Ubuntu)
make install
```

Modules are installed into Guile's site directories; the executable is
installed into `$(prefix)/bin`.  `./configure --prefix=DIR` overrides the
prefix.  `make uninstall` removes them.

## Versioning

`.LACO-VERSION` is the single source of truth:

```sh
LACO_MAJOR_VERSION=0
LACO_MINOR_VERSION=6
LACO_MICRO_VERSION=1
LACO_EFFECTIVE_VERSION=0.6.1
```

The build generates `laco/version.scm` (the version string and the 3-byte
version vector written into the LEF header) from this file; nothing else has
to be edited for a release.  To cut a release, update `.LACO-VERSION`, run
`make`, commit, and tag `vX.Y.Z`.

## Limitations

- There is no `call/cc`; SRFIs requiring first-class continuations are out
  of reach.  The SRFI-1 reference suite compiles and passes unchanged.
- Macro hygiene is implemented with documented scope cuts — see
  [CAVEATS.md](CAVEATS.md).
- Output is Animula LEF bytecode, not portable across Scheme implementations.

## License

GPL-3.0-or-later.  See [COPYING](COPYING).

## More

- [Animula documentation](https://github.com/hardenedlinux/animula-docs)
- [R7RS libraries in laco](R7RS-LIBRARIES.md)
- [Known limitations and scope cuts](CAVEATS.md)
