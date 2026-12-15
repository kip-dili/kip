# A self-hosting Kip compiler for x86-64 Linux

[derleyici.kip](derleyici.kip) is the compiler's entry point. It imports
the compiler modules, reads the program and standard library, and builds
a static ELF64 executable. The compiler, command-line driver, machine code
generator, linker and runtime are written in Kip. The native compiler
issues Linux system calls directly. It has no dynamic loader or library
dependencies.

## Build and run

From the repository root, run the following commands.

```bash
kipc/bootstrap.sh
kipc/kipc -o target/kipc/sum tests/succeed/tam-sayı-toplamı.kip
target/kipc/sum
```

The example prints `7`. The [kipc](kipc) symlink points to the second
native generation under `target/kipc`. You can also compile and run in
one step, pass arguments to a program or request declaration messages.

```bash
kipc/kipc --exec tests/succeed/exec-args.kip one two
kipc/kipc --test tests/succeed/dpll.kip
kipc/kipc --no-prelude -o target/kipc/explicit my-program.kip
```

Use `--no-prelude` with a file that imports its own dependencies. The
module search starts at the input file's directory and falls back to
`lib`. The compiler locates its sources and library relative to its
executable under `target/kipc`. Set `KIP_ROOT` to the repository root if
you move the compiler elsewhere. Programs it produces can run on their
own, including after the source files have been removed.

## Rebuild with Kip alone

Once you have one native compiler, these two invocations reproduce it.
Both run with an empty environment and search path.

```bash
env -i PATH= ./kipc/kipc -o target/kipc/next kipc/derleyici.kip
env -i PATH= ./target/kipc/next -o target/kipc/again kipc/derleyici.kip
cmp target/kipc/next target/kipc/again
```

An existing native compiler can also start the check in
[bootstrap.sh](bootstrap.sh). Run
`KIPC_NATIVE_SEED="$PWD/kipc/kipc" kipc/bootstrap.sh`. The compiler needs
the numbered Kip modules, `derleyici.kip`, `kipc/yerel/*.kip`, the
standard library in `lib`, and the [dictionary data](../lib/sozluk).
Generated programs retain the source path for diagnostics, relative file
access and the argument list. Use the same input path for binary comparisons.

## First build from the repository toolchain

The one-time bootstrap from a fresh checkout needs Bash, the Rust
toolchain for the repository's original compiler, and `xxd`. A compatible
existing `kip` binary can be selected with `KIPC_SEED` to skip Cargo.

1. The original `kip compile` builds `stage0` from the numbered compiler
   modules and [tohum.kip](tohum.kip). This entry point uses only the
   original language's text I/O.
2. `stage0` compiles [derleyici.kip](derleyici.kip). The Kip backend
   constructs the entire ELF image, including its headers and resolved
   addresses. The bootstrap script transfers the bytes once through the
   original UTF-8 output stream as hexadecimal text. `xxd -r -p` decodes
   this stream into `stage1`.
3. `stage1` reads the Kip modules and writes `stage2` directly. `stage2`
   then writes `stage3`. The script clears the environment and `PATH`
   for both invocations, compares all three native binaries byte for byte
   and prints their SHA-256 hashes.

After this handoff, the Kip driver handles binary output, file permissions
and program execution. Rebuilding from a native compiler requires no
Cargo, Rust, assembler, external linker, Foma or hex conversion tool.

## Implementation

The front end builds a tree from Kip words and groups, resolves inflected
names, checks declarations and patterns, and lowers expressions to
branches, local bindings and calls. The [machine code generator](11-makine.kip)
emits x86-64 instruction bytes. The [linker](12-bağlama.kip) computes
function addresses, resolves references and places constants inside the
read-only executable segment. A separate writable segment holds the stack,
globals and heap.

[The runtime](yerel) uses a low-level subset of Kip. Its
[lowering pass](10-yalın.kip) uses the same scanner, grouping and machine
code generator. Each value in this subset is one machine word, parameters
are positional, and a nonzero word selects the true branch. Operations
such as `oku`, `koy`, `ayır` and `sistem` lower to memory access, allocation
and Linux system calls. This layer implements tagged values, arbitrary
precision integers, decimal conversion, UTF-8 strings, collections,
partial application, overload resolution and the [native CLI](yerel/sürücü.kip).

[The spelling checker](08-sözlük.kip) traverses a compact projection of
TRmorph. [The conversion utility](sozluk/üret.kip) describes how to refresh
the checked-in data when the upstream dictionary changes. The data is
distributed under the [TRmorph license](../vendor/TRmorph-LICENSE).

## Verification

```bash
kipc/test.sh
python3 benchmarks/native/verify.py --interpreter target/release/kip \
    --compiler kipc/kipc --mode executable --jobs 6
python3 benchmarks/native/typed_semantics.py --interpreter target/release/kip \
    --compiler kipc/kipc --mode executable --jobs 6
```

The first command checks typed constants and runs the repository's
`succeed` and `fail` integration suites using the native compiler. The
second checks program output, diagnostics, exit status and file effects
against the original interpreter. It removes the source fixtures before
running each ELF. The last checks overloads, closures, partial application,
module imports and I/O. Cargo and Python run the test harnesses.

## Scope

This is a batch compiler for x86-64 Linux. It does not implement the
REPL, formatter, language server, JavaScript or Rust source export.
The front end uses a smaller set of Turkish inflection and type rules
than the original toolchain. Some checks occur at run time. Unusual
inflections, malformed input and non-Turkish Unicode case conversions
can differ from the original. The runtime allocates from a fixed arena
without garbage collection. Very large inputs, deep recursion and
long-running programs can exhaust memory.
