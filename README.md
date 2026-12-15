# Kip

Kip (meaning "grammatical mood" in Turkish) is an experimental programming language that uses Turkish grammatical cases as part of its type system. It demonstrates how natural language morphology—specifically Turkish noun cases and vowel harmony—can be integrated into programming language design.

This is a research/educational project exploring the intersection of linguistics and type theory, not a production programming language.

There is also [a tutorial in Turkish](https://github.com/joom/kip/wiki/K%C4%B1lavuz) and [a tutorial in English](https://github.com/joom/kip/wiki/Tutorial) that explains how to write Kip programs.

Try the [Turkish walkthrough](examples/haller.md) to run and compile a small program that dispatches on grammatical case.

> [!NOTE]
> Kip is experimental. Expect changes in syntax and behavior over time.

For you to get a taste of what Kip looks like, here is an example program that reads a name and prints a greeting:

```
selamlamak,
  isim için okuyup,
  ("Merhaba "yla ismin birleşimini) yazmaktır.

selamla.
```

## Table of Contents

- [Language Features](#language-features)
- [Installation](#installation)
- [Native Compiler](#native-compiler)
- [Editor Plugins](#editor-plugins)
- [WASM Playground](#wasm-playground)
- [Bytecode Cache](#bytecode-cache)
- [Project Structure](#project-structure)
- [Testing](#testing)
- [Morphological Analysis](#morphological-analysis)
- [License](#license)

## Language Features

### Turkish Grammatical Cases as Types

Kip uses Turkish noun cases (ismin halleri) to determine argument relationships in function calls:

| Case | Turkish Name | Suffix | Example |
|------|-------------|--------|---------|
| Nominative | Yalın hal | (none) | `defter` |
| Accusative | -i hali | -i, -ı, -u, -ü | `sayıyı` |
| Dative | -e hali | -e, -a | `sayıya` |
| Locative | -de hali | -de, -da, -te, -ta | `listede` |
| Ablative | -den hali | -den, -dan, -ten, -tan | `listeden` |
| Genitive | Tamlayan eki | -in, -ın, -un, -ün | `sayının` |
| Instrumental | -le eki | -le, -la, ile | `sayıyla` |
| Possessive (3s) | Tamlanan eki | -i, -ı, -u, -ü, -si, -sı | `ardılı` |

### Flexible Argument Order

Because Turkish cases mark grammatical relationships explicitly, Kip allows flexible argument ordering. These two calls are equivalent:

```
(5'le 3'ün farkını) yaz.
(3'ün 5'le farkını) yaz.
```

As long as arguments have different case suffixes or different types, Kip can determine which argument is which.

### Inductive Data Types

Define algebraic data types with Turkish syntax:

```
Bir doğruluk ya doğru ya da yanlış olabilir.

Bir trafik-ışığı
ya kırmızı
ya sarı
ya da yeşil
olabilir.
```

### Polymorphic Types

Type variables are supported for generic data structures:

```
Bir (öğe listesi)
ya boş
ya da bir öğenin bir öğe listesine eki
olabilir.
```

### Pattern Matching

Pattern match using the conditional suffix `-sa/-se`:

```
(bu doğruluğun) tersi,
  bu doğruysa, yanlış,
  yanlışsa, doğrudur.
```

Supports nested pattern matching, binders, and wildcard patterns (`değilse`):

```
(bu trafik-ışığının) eylemi,
  bu kırmızıysa, "Dur",
  sarıysa, "Hazırlan",
  yeşilse, "Geç"tir.
```

### Constants

Define named constants with a definition sentence:

```
merhaba, "Merhaba"'dır.
dünya, "Dünya"'dır.
```

### Effects and I/O

Sequencing with `-ip/-ıp/-up/-üp` suffixes and binding with `için`:

```
selamlamak,
  isim için okuyup,
  ("Merhaba "yla ismin birleşimini) yazmaktır.
```

### Built-in Types and Operations

**Integers (`tam-sayı`):**
- Arithmetic: `toplamı`, `farkı`, `çarpımı`
- Comparison: `eşitliği`, `küçüklüğü`, `büyüklüğü`
- Other: `faktöriyeli`

**Strings (`dizge`):**
- `uzunluğu` - length
- `birleşimi` - concatenation
- `tam-sayı-hali` - parse as integer

**I/O:**
- `yazmak` / `yaz` - print to stdout
- `okumak` / `oku` - read from stdin

### Comments

```
(* This is a comment *)
```

### Literals

```
5'i yaz.              (* Integer literal with case suffix *)
"merhaba"'yı yaz.     (* String literal with case suffix *)
3.14'ü yaz.           (* Floating-point literal with case suffix *)
```

## Installation

### Building

Install Rust 1.92 or newer with Cargo, then run these commands from the repository.

```bash
cargo build --locked --release
./install.sh
```

Run `target/release/kip` from the checkout or `kip` after installing. The
executables embed TRmorph and the Kip standard library.

### Running

If you have installed to PATH, you can do:

```bash
# Start REPL
kip

# Execute a file
kip --exec path/to/file.kip

# Run in test mode (non-REPL, definition logs enabled)
kip --test path/to/file.kip

# Build/update .iz caches for a file or directory tree
kip --build path/to/file-or-dir

# Generate JavaScript
kip --codegen js path/to/file.kip

# Generate strict ES modules into a directory
kip --codegen js-modules --outdir ./out path/to/file.kip
# then run:
node ./out/entry.mjs

# Choose diagnostic language
kip --lang tr --exec path/to/file.kip
kip --lang en --exec path/to/file.kip

# Disable automatic loading of lib/giriş.kip
kip --no-prelude --exec path/to/file.kip
```

For the non-interactive playground runner binary:

```bash
cargo run --release --bin kip-playground -- --exec path/to/file.kip
cargo run --release --bin kip-playground -- --codegen js path/to/file.kip
```

The `js-modules` target writes `runtime.mjs`, numbered modules for the
compiled source, and `entry.mjs` to initialize and run them in order.

### Formatting

`kip fmt` formats Kip source in place. Run it with no files to format stdin
to stdout, or use `--check` to report files that need formatting.

```bash
kip fmt program.kip
kip fmt --check program.kip
```

The command and language server use the same fixed style. The formatter puts
complete statements on separate lines and gives simple matches consistent
clause breaks. It wraps long expressions at token boundaries, using delimiter
and clause structure for indentation. It preserves comments, literal spellings,
and the layout that can affect how nested matches are parsed.

### Checking a Program

`kip check` parses and type-checks a file and its imports without evaluating
the program. Use `--json` to read the result from a script or an editor.

```bash
kip check --json examples/haller.kip
```

The version 1 report has `ok`, `diagnostics`, and `calls` fields. Resolved
calls identify the selected declaration and how supplied arguments map to
its parameters. Diagnostics include a stable code and any overload
rejections observed while checking. Source ranges use zero-based lines,
UTF-16 columns, and byte offsets. The command exits with status 1 when
source checking fails.

### Native Compiler

The [self-hosting compiler written in Kip](kipc/README.md) produces
static x86-64 Linux executables directly. Run `kipc/bootstrap.sh` to
build it from the original compiler and compare three native generations
byte for byte. After the first build, rebuild using only Kip with
`kipc/kipc -o target/kipc/next kipc/derleyici.kip`.

`kip compile` compiles Kip source to an x86-64 Linux executable. It loads the
standard prelude and resolves imports at compile time. The executable uses
the normal Linux system libraries and runs directly.

```bash
cargo build --locked --release --bin kip
target/release/kip compile -o hello path/to/hello.kip
./hello
```

By default `kip compile` writes the executable next to the input and uses the
source stem as its name. Programs keep the source directory as their base
for source-relative file operations. Add import directories with `-I DIR`,
skip the automatic prelude with `--no-prelude`, or select diagnostic
language with `--lang tr|en`.

`--emit=rust` writes the same Rust source that `kip compile` uses to build
executables. Omit `-o` to write it to stdout. Imports and type checking run
before emission. The generated source uses the Rust standard library and
contains program-specific types, functions, and overload branches.

`kip compile` specializes pure scalar functions when it can verify the overload,
argument order, and result type. Applications whose winner depends on the
values supplied at run time use generated dispatch.

```bash
target/release/kip compile --emit=rust -o dpll.rs tests/succeed/dpll.kip
rustc --edition=2024 -O dpll.rs -o dpll
./dpll
```

`KIPC_RUSTC` selects the Rust compiler for executable builds. By default
`kip compile` uses the toolchain that built Kip, or `rustc` on `PATH`.

### Language Server (kip-lsp)

`kip-lsp` speaks LSP over stdio. You can run it directly for editor integration:

```bash
cargo run --release --bin kip-lsp
```

#### PATH guidance

Make sure `kip-lsp` is on your `PATH`, or configure your editor to call the
absolute path to `target/release/kip-lsp`.

## Editor Plugins

This repository includes:
- a Visual Studio Code extension in `vscode-plugin/`
- a Vim/Neovim plugin in `.vim/`

Both use `kip-lsp`.

### Visual Studio Code Plugin

With `node` and `npm` on your `PATH`, build and export a VSIX from the
repository root. CI uses Node.js 22.

```bash
./build-vscode-extension.sh
```

The script writes `target/vscode-extension/kipdili.vsix`. Add `--install` to
install the extension and its matching `kip-lsp` language server. This option
requires Cargo and the VS Code `code` command on your `PATH`.

```bash
./build-vscode-extension.sh --install
```

To run the extension in the VS Code Extension Development Host, install
`kip-lsp` first and run these commands from the repository root.

```bash
cd vscode-plugin
npm ci --ignore-scripts
npm run compile
code --extensionDevelopmentPath=.
```

In the Visual Studio Code Extension Development Host, open a `.kip` file.

Useful Visual Studio Code settings:

```json
{
  "kip.languageServerPath": "kip-lsp",
  "kip.languageServerArgs": [],
  "kip.trace.server": "off"
}
```

Set `kip.languageServerPath` and `kip.languageServerArgs` in user settings. The extension ignores workspace values for these process-launch settings.

### Vim Plugin

The plugin files are already in the repo under `.vim/`:
- `.vim/ftdetect/kip.vim`
- `.vim/syntax/kip.vim`
- `.vim/plugin/kip.vim`

Prerequisites:
- `kip-lsp` available on `PATH` (or set `g:kip_language_server_path`)
- Neovim built-in LSP, or `vim-lsp`, or `coc.nvim`

Use directly from this repo by adding the runtime path:

```vim
" ~/.vimrc or init.vim
set runtimepath+=/absolute/path/to/kip/.vim
```

Or copy the folders into your Vim config:

```bash
cp -R .vim/ftdetect ~/.vim/
cp -R .vim/syntax ~/.vim/
cp -R .vim/plugin ~/.vim/
```

Plugin options:

```vim
let g:kip_language_server_path = 'kip-lsp'
let g:kip_language_server_args = []
let g:kip_trace_server = 'off'
let g:kip_lsp_autostart = 1
```

Plugin commands:
- `:KipLspInfo` shows effective Kip LSP settings
- `:KipLspRestart` restarts the configured LSP client

## WASM Playground

A browser playground can be built from source under `playground/`. It compiles the
non-interactive runner (`kip-playground`) and reactor entrypoint (`kip-playground-reactor`)
to `wasm32-wasi` and ships a small HTML/JS harness that runs Kip in the browser.

See `playground/README.md` for prerequisites, toolchain setup, and build steps.

## Bytecode Cache

`kip --build` type-checks a `.kip` module and caches its parsed statements in a
sibling `.iz` file. Kip reuses the cache when the source, dependency contents,
and resolved import paths all match. Explicit source files with other
extensions are type-checked without a sidecar.

If you want to force a fresh parse and type-check, delete the `.iz` file next to the source.

> [!IMPORTANT]
> `.iz` files include a compiler hash. If the compiler changes, the cache is invalidated automatically.

## Project Structure

```
src/
├── main.rs             - CLI entry point
├── bin/                - Language server and playground entry points
├── parser/             - Expression and type parsing
├── typecheck/          - Type inference and pattern coverage
├── runtime/            - Evaluation, primitives, and reduction traces
├── codegen/            - JavaScript target runtime
├── language_server/    - Editor features and indexing
└── morphology.rs       - TRmorph lookup

lib/                     - Kip standard library and prelude
vendor/trmorph.fst       - Bundled TRmorph transducer
tests/                   - Rust integration harness, original fixtures, and expected outputs
playground/              - Browser playground and WASI build scripts
vscode-plugin/           - VS Code extension
```

## Testing

Install Node.js for the JavaScript parity tests. Cargo builds the Kip
executables and runs the fixture suite.

```bash
cargo test --locked
```

Test categories:
- `tests/succeed/` - Programs expected to parse, typecheck, and run successfully
- `tests/fail/` - Programs expected to fail during parsing, typechecking, or evaluation
- `tests/repl/` - REPL interaction tests with expected outputs
- `tests/lsp/` - LSP server functionality tests (hover, completion, diagnostics, etc.)

The suite uses the Cargo-built `kip` and `kip-lsp` binaries by default and
looks for `node` on `PATH`. To list or filter the discovered cases, use
`cargo test --test integration -- --list` or `cargo test --test integration -- lsp::`.

Useful test env vars:
- `KIP_BIN`: path to a specific `kip` executable
- `KIP_LSP_BIN`: path to a specific `kip-lsp` executable
- `NODE_BIN`: path to a specific `node` executable

## Benchmarks

From the repository root on x86-64 Linux, run the benchmark suite with
Python 3.10+ and the Rust toolchain installed.

```bash
python3 benchmarks/benchmark.py
```

The runner builds `kip` from the current checkout. It checks
the output of both execution modes on SAT and UNSAT instances, prime
generation, tail recursion, list operations, and startup. The Markdown
report at `target/kip-benchmark.md` records the revision and median
interpreter, compiled Kip, and compilation times. Use `--runs` to set the
number of repetitions and `--report` to choose an output path.

### Reducing a Native Disagreement

```bash
python3 benchmarks/native/reduce.py program.kip -o reduced.kip
```

The reducer builds Kip from the checkout, compares interpreter and native
behavior in fresh copies, and removes lines while preserving both outcomes.
It compares exit status, stdout, stderr, and file changes, then replays the
result before writing it. Use `--root` to include a wider import or data
directory and `--compiler` to compare an archived compiler command.

## Morphological Analysis

Kip uses [TRmorph](https://github.com/coltekin/TRmorph) for Turkish morphological analysis. When a word has multiple possible parses (e.g., "takası" could be "taka + possessive" or "takas + accusative"), Kip carries all candidates through parsing and resolves ambiguity during type checking.

For intentionally ambiguous words, use an apostrophe to force a specific parse: `taka'sı` vs `takas'ı`.

## License

See LICENSE file.
