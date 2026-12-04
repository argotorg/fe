# Fe CLI behavior (current implementation)

This document describes the **current** behavior of the `fe` CLI as implemented in this repository (crate `crates/fe`).
It is not a stability guarantee.

## Conventions

### Global options

- `--color <auto|always|never>`: controls colored output (default: `auto`).

### Unstable developer tracing

`fe dev trace emit` produces compiler-derived trace JSONL with phase-owned MIR facts, source-local display names, MIR storage decisions, Sonatina trace-view CFG/loop facts through a Fe adapter, and actual EVM bytecode instruction/gas facts. It accepts a standalone `.fe` file, an ingot directory, or a workspace member name; one bundle covers every runtime module and contract of the target (workspace roots are rejected, pass a member). The target must compile: a bundle asserts compiler-emitted provenance, so emission prints the diagnostics and refuses if `fe check` would fail. Backend storage allocation, target bytecode loop membership, and zext causality are still explicit gaps. Whole-file code-object source attribution is coarse and should be read as low confidence. `fe dev trace validate` re-checks an emitted bundle and reports the schema-validation summary.

```
fe dev trace emit crates/fe/tests/fixtures/trace/fib_demo.fe --out target/fib.trace.jsonl
fe dev trace validate --from target/fib.trace.jsonl
```

`fe dev debug emit --format ethdebug` derives an ethdebug instruction/source artifact from a validated trace bundle; `fe dev debug validate` re-checks an artifact (and its optional Fe origin/confidence attribution details).

```
fe dev debug emit --format ethdebug --from target/fib.trace.jsonl --out target/fib.ethdebug.json --attribution-details target/fib.attribution-details.json
fe dev debug validate --format ethdebug --input target/fib.ethdebug.json --attribution-details target/fib.attribution-details.json
```

Emit also prints a per-program human-readable attribution summary, including when no
attribution details file is requested. Its counts describe the emitted view;
they are not a completeness guarantee and are not a machine-readable API.

#### Attribution and capability contract

The observable compiler path supports contract creation/runtime sections, not
standalone `main` sections. It provides partial instruction attribution, not
complete source coverage or exhaustive transformation history. An exact path
in the recorded graph is not proof that every contributing source origin was
recorded. Shared generated paths must not select one requesting statement as
their unique source; per-site mappings remain useful where justified.

The fact schema and relational projections already represent types, lexical
scopes, variables, and location ranges. This does not mean the compiler
populates all of them: the current source-local producer emits unknown types
and absent scopes, and the EVM trace path does not provide physical variable
location ranges. Backend unmapped reasons are validated in aggregate and
preserved per emitted instruction as typed `attribution_gap` facts. The debug
bundle and optional attribution details expose them as
`classification_reason`, including
missing provenance, missing machine instructions, label/fixup-only emission,
synthetic emission, unknown backend reasons, and missing PC-map entries.
`NoSourceAttributionEvidence` identifies an unmapped instruction without a
more specific explanation; it does not establish why the evidence is missing.
Consumers must not interpret these missing capabilities as complete negative
evidence.

Source identities belong to HIR/MIR, transformation relationships to the
transform that knows them, and emitted layout to the backend/linker. Exporters
project those facts; they must not invent missing attribution. The shared
panic regression exercises generated-block reuse at O0/O2 in both statement
orders. A separate optimized mask canary checks a surviving constant's source
against genuine contributors and a live neighboring expression. These are
bounded semantic checks, not general optimizer fusion or multi-parent history.

The debug artifact uses a Fe-specific versioned schema, not an upstream
ethdebug program document. Its wrapper, absent contract definitions, and absent
source contents require adaptation before stock-consumer use. The local
validator checks the Fe schema, not upstream conformance or debugger behavior.
Code-object export accepts the typed EVM creation and runtime kinds only;
native, unknown, and mixed EVM/unsupported bundles are rejected rather than
partially exported. The attribution index uses the same admission rule.
Trace emission compiles
separately from ordinary build/test execution, so it is not yet a bundle bound
to the exact artifact executed by a failing test. These developer interfaces
are not a stable, target-neutral instrumentation format.

Trace bundles currently use schema v2, and attribution details use schema
`fe-ethdebug-attribution-details-v1`. Version matching is exact. Attribution
details are an experimental implementation detail with no compatibility
guarantees. They may change or disappear, so regenerate older experimental
outputs rather than relying on compatibility.

### Output streams

- **Stdout**: “normal” command output (e.g. artifact paths, formatted file paths, dependency trees).
- **Stderr**: diagnostics, errors, warnings, and hints.

### Message prefixes

User-facing diagnostics follow these conventions:

- `Error: ...` for errors (typically causes non-zero exit for `build`, `check`, `test`, `fmt --check`).
- `Warning: ...` for non-fatal warnings.
- `Hint: ...` for suggestions following an error.

The CLI intentionally does **not** use emoji/icon markers.

### Exit codes

- `0` on success.
- `1` on failure.
- `2` on CLI usage/argument parsing errors (emitted by `clap`, e.g. unknown flags or missing values).

Notable exceptions:

- `fe check` / `fe build` / `fe tree` on a workspace root with **no members** prints a warning explaining why (no members configured, or configured paths don't exist) and exits `0`.

### Paths and UTF-8

Many CLI paths use `camino::Utf8PathBuf` internally. If a relevant path (including the current directory) is not valid UTF-8, the CLI may error.

### Colors

Some subcommands emit ANSI-colored output:

- `fe fmt --check` prints colored diffs.
- `fe test` prints colored `ok` / `FAILED`.
- `fe tree` renders cycle nodes in red via ANSI escape codes.

Color emission is controlled by `--color` and respects common environment conventions (`CLICOLOR_FORCE`, `NO_COLOR`, `CLICOLOR`) in `auto` mode.

## Target resolution (paths vs workspace member names)

Several subcommands take a single “target” argument which can be:

- a **standalone** `.fe` file,
- a **directory** containing `fe.toml` (ingot root or workspace root),
- or a **workspace member name** (when run from within a workspace context).

The general rules are:

1) **`fe.toml` file paths are rejected**. Pass the containing directory instead.
2) A path that is a **file** must end in `.fe` to be treated as a source file.
3) A path that is a **directory** must contain `fe.toml` to be treated as a project.
4) A **workspace member name** is only considered when the argument:
   - looks like a name (ASCII alphanumeric and `_`), and
   - the current working directory is inside a workspace context that contains a matching member.
   - If the argument also exists as a filesystem path, the CLI requires that the name and path refer to the same member (see disambiguation below).
   - Note: name lookup uses the workspace’s “default selection” of members. If the workspace `fe.toml` sets `default-members`, only those members are considered by default; non-default members may need to be targeted by path.

### Disambiguation: “name” vs existing path

If the argument both:

- looks like a workspace member name, **and**
- exists as a path,

then the CLI requires that they refer to the **same** workspace member; otherwise it errors with a disambiguation message (e.g. “argument matches a workspace member name but does not match the provided path”).

### Standalone vs ingot context for `.fe` files

For `build` and `check`:

- If you pass a `.fe` file that lives under an **ingot** (nearest ancestor `fe.toml` parses as an ingot config), the command runs in **ingot context** (so imports resolve as they would from the ingot).
  - Override: `--standalone` forces standalone mode for that `.fe` file target.
- If you pass a `.fe` file that lives under a **workspace root** (nearest ancestor `fe.toml` parses as a workspace config), the command treats the file as **standalone** unless you explicitly target the workspace/ingot by passing a directory or member name.

## Project target

`target` in `fe.toml` sets the machine a project compiles for: `"evm"`, `"native"` or `"wasm"`.
`fe check`, `fe build` and `fe test` then use that target's backend without `--backend`.

```toml
[ingot]
name = "tool"
version = "0.1.0"
target = "native"
```

The first of these that applies sets the target:

1. `--backend`.
2. `target` in the ingot's `fe.toml`.
3. `target` in the `fe.toml` of the workspace that has the ingot as a member.
4. The default, `evm`.

A standalone `.fe` file has no project, so it uses `--backend` or the default.

A command compiles for one target, so the workspace members it selects can't set different ones. If
they do, it errors: select one with `--ingot`, or pass `--backend`. `fe test` paths can't either. An
ingot without a target works on every target, and takes the one the others set.

Every dependency of a compiled ingot that sets a target must match the command's. Other commands,
such as `fe tree`, don't check targets.

The language server reads `target` too, when it starts and when a `fe.toml` changes. It has one
target at a time, so if the projects it has open set different ones, it warns and checks them all
for the default.

## `fe build`

Compiles Fe contracts to EVM bytecode.

Builds use the Sonatina codegen pipeline and generate EVM bytecode directly.

### Synopsis

```
fe build [--standalone] [--contract <name>] [--optimize <level>] [--out-dir <dir>] [--report [--report-out <out>] [--report-failed-only]] [path]
fe build --from-metadata <PATH|-> [--contract <name>] [--optimize <level>] [--out-dir <dir>] [--emit <artifacts>]
fe build --standard-json [FILE|-]
```

If `path` is omitted, it defaults to `.`.

### Inputs

`fe build` accepts:

- a `.fe` file path (standalone mode unless the file is inside an ingot; see above),
- an ingot directory (contains `fe.toml` parsing as `[ingot]`),
- a workspace root directory (contains `fe.toml` parsing as `[workspace]`),
- a workspace member name (when run from inside a workspace).

### Output directory

- Standalone `.fe` file default: `<file parent>/out`
- Ingot directory default: `<ingot root>/out`
- Workspace root default: `<workspace root>/out`
- Override: `--out-dir <dir>`
  - If `<dir>` is relative, it is resolved relative to the **current working directory**.
  - Note: default output directories are derived from the **canonicalized** (absolute) target path, so the printed `Wrote ...` paths are absolute by default unless `--out-dir` is set.

### What gets built

#### Standalone `.fe` file target

- The compiler analyzes the file’s top-level module.
- Contracts are discovered and, by default, **all** contracts in that module are built.

#### Ingot target

- The ingot and its dependencies are resolved/initialized.
- `src/lib.fe` is treated as the ingot’s root module. If it is missing, the CLI behaves as if an empty `src/lib.fe` existed (a “phantom” root module).
- Contracts are discovered across the ingot’s entire source set (`src/**/*.fe` top-level modules), not only `src/lib.fe`.
- By default, **all** discovered contracts are built.
- Contracts in different modules may share a name. A contract whose name is shared is built under its module path joined with `__`, for example `lib__a__C` for `C` in `src/a.fe`; the ingot's name is added only if the module path is not enough. Contracts whose names are not shared keep their own name. A contract has the same name whichever module or contract is being built, and that name is the artifact name used below and by `--contract`. The name `main` is reserved for the root module's executable.

#### Workspace root target

Workspace builds use a **flat output directory**:

- All member artifacts are written directly into the same `out` directory.
- Before building, the CLI checks for **artifact name collisions** across workspace members:
  - Artifact filenames are derived from a sanitized contract name (see below).
  - Collision detection is **case-insensitive** (e.g. `Foo` and `foo` collide) to avoid filesystem-dependent behavior on case-insensitive filesystems.
  - If multiple contracts (possibly from different members) map to the same artifact base name, the build errors and lists the conflicts.

Workspace member selection:

- The set of members considered is the workspace’s “default selection”.
  - If `default-members` is present, only those members are built.
  - Otherwise, all discovered members are built (including any `dev` members).
- Workspace builds skip members with **zero** contracts; if all selected members have zero contracts, the build fails with `Error: No contracts found to build`.

### Contract selection: `--contract <name>`

- For standalone files and ingots:
  - `<name>` selects the contracts whose artifact name or source name it is. If it selects exactly one, only that contract is built.
  - If it selects several (contracts that share the source name `<name>`), the build errors and lists their artifact names and source files; pick one by artifact name.
  - If not found, the build errors and prints “Available contracts:” with a list of artifact names.
- For workspace roots:
  - A member contains the contract when one of its contracts has `<name>` as its artifact or source name.
  - If **exactly one** workspace member contains the contract, that member is built for that contract, selected as above.
  - If **zero** members contain the contract, it errors.
    - It also prints “Available contracts:” for the workspace (unique contract names), capped at `50`, followed by `... and N more` if applicable.
  - If **multiple** members contain the contract, it errors and prints a “Matches:” list and a hint to build a specific member by name or path.

### Optimization

Optimization is controlled by `--optimize <level>` / `-O <level>`.

Defaults:

- `--optimize` defaults to `1`.
- Supported levels:
  - `0`: none
  - `s`: size-oriented
  - `1`: balanced (default)
  - `2`: aggressive


### Artifacts and filenames

For each built contract, `fe build` writes (depending on `--emit`):

- `<out>/<contract>.bin` (deploy bytecode, hex + trailing newline)
- `<out>/<contract>.runtime.bin` (runtime bytecode, hex + trailing newline)
- `<out>/<contract>.abi.json` (Solidity-compatible ABI; only when `--emit abi`)
- `<out>/<contract>.metadata.json` (Solidity-standard contract metadata for verifiers like Sourcify; only when `--emit metadata`)
- `<out>/<contract>.sizes.txt` (code bytes of each function in the runtime and init sections, largest first, below each section's split into code, data and embedded bytes and, for the runtime section, the 51 trailer bytes of the metadata hash; only when `--emit sizes`)

For the Sonatina backend, `.bin` is the **init section** bytes and `.runtime.bin` is the **runtime section** bytes.

With the optional `sp1` Cargo feature, `fe build --backend sp1 <file.fe>` compiles
a standalone `pub fn main() -> i32` guest to SP1 RV64IM. The default output is
`<out>/<file>.elf`; `--emit ir` writes `<out>/<file>.sp1.sona`, and `--emit elf,ir`
writes both. ELF linking requires the pinned Succinct toolchain configured through
`SONATINA_SP1_TOOLCHAIN`. See the [SP1 guide](tests/sp1/README.md) for installation,
guest input and public values, and proof verification tests.

### Native output

With the optional `cranelift` Cargo feature, `fe build --backend native` compiles for the host
(x86-64 Linux, AArch64 Linux or AArch64 macOS). `--emit` selects:

- `executable` (the default): `<out>/<name>`, entered at the root module's
  `pub fn main()`, which exits with 0, or `pub fn main() -> i32`, whose result is the exit status.
- `object`: `<out>/<name>.o`, the object of the `#[unsafe(export)]` functions in the file or ingot.
- `staticlib`: `<out>/lib<name>.a`, a static library holding that object.
- `ir`: `<out>/<name>.native.sona`, the Sonatina IR of the executable or, with `object` or
  `staticlib`, of the library.

`object` and `staticlib` build a library, which needs no `main` and cannot be combined with
`executable`. A workspace build selects the members with a `main`, or for a library, the members
with an `#[unsafe(export)]` function.

#### Exported functions

`#[unsafe(export)]` on a free `pub fn` defines it in native output under its own name, with the
platform's C calling convention, even when no Fe code calls it. It is `unsafe` because symbols are
global: an export replaces any other definition of its name for this object and possibly for code
linked with it, so you must ensure it does what every caller of that name expects. That includes
`memcpy`, `memset` and `memmove`, which the compiler calls on its own with their C meanings, and
`malloc`, `realloc`, `free`, `write`, `fflush` and `abort`, which `core::rt` calls (replace
`malloc`, `realloc` and `free` together):

```fe
#[unsafe(export)]
pub fn add(_ a: i64, _ b: i64) -> i64 {
    a + b
}

#[unsafe(export)]
pub fn fill(_ data: *u8, _ len: usize, _ byte: u32) {
    for i in 0..len {
        unsafe { *core::ptr::offset_bytes(data, i) = byte.downcast_truncate() }
    }
}
```

An exported function cannot be generic or take `uses` effects, and its parameters and result
must be `i32`, `u32`, `i64`, `u64`, `usize`, `isize` or raw pointers, which C declares as
`int32_t`, `uint32_t`, `int64_t`, `uint64_t`, `size_t`, `ptrdiff_t` and pointers. Its symbol must
be unique, must not start with `__fe_`, and must not be `environ`, a C variable native code reads.
A Fe `extern` declaration of the same symbol calls the exported function, and must have the same
signature. An executable defines its
exported functions too. EVM and WebAssembly builds and SP1 guests reject `#[unsafe(export)]`.

#### Linking host code

`--link <PATH>` links an object file or archive into a native executable, and
`--link-lib <NAME>` links a library as the C compiler's `-l<NAME>`, found on its library path
(such as `LIBRARY_PATH`). Both repeat, and both apply only to `--emit executable`. They let C or
Rust code implement a Fe `extern` function, and call the executable's `#[unsafe(export)]` functions back:

```fe
extern {
    fn host_apply(_ x: i64) -> i64
}

#[unsafe(export)]
pub fn twice(_ x: i64) -> i64 {
    x * 2
}

pub fn main() -> i32 {
    if unsafe { host_apply(21) } == 42 { 0 } else { 1 }
}
```

```
cc -c host.c -o host.o
fe build --backend native --link host.o main.fe
```

A Rust `staticlib` links with its `native-static-libs` (from `rustc --print native-static-libs`)
as `--link-lib` options:

```
fe build --backend native --link target/release/libhost.a --link-lib gcc_s --link-lib m main.fe
```

#### Linking a native library

A library needs only the C library: native code calls `malloc`, `realloc`, `free`, `memmove`,
`write`, `fflush` and `abort`, and the `extern` functions its Fe code calls, such as `clock` for
`std::native::cpu_clock_ticks`. C and Rust programs link the C library by default, so a C program
needs only the Fe library:

```
fe build --backend native --emit staticlib --out-dir out mylib.fe
cc main.c -Lout -lmylib -o main
```

A Rust program declares the functions in an `unsafe extern "C"` block and links the library,
for example from its `build.rs`:

```rust
println!("cargo:rustc-link-search=native=path/to/out");
println!("cargo:rustc-link-lib=static=mylib");
```

A panic in an exported function reports on stderr and aborts the whole process, as in a Fe
executable. A library's other functions are local symbols, so two Fe libraries can be linked into
one program as long as their exported symbols differ.

### WebAssembly output

With the optional `wasm` Cargo feature, `fe build --backend wasm <path>` compiles
a standalone `.fe` file or an ingot to a WebAssembly module (32-bit pointers, one linear
memory). Its exports are the `#[unsafe(export)]` functions of the file or ingot, in any of its
modules, as in native output (see "Exported functions"): each is exported under its own name,
two of one name are an error, and a `pub fn` without the attribute is not an export. The
module also exports its memory as `memory`. An export may call the rest of the ingot and its
dependencies, whose own exports are not exports of the module. An export cannot be generic,
but unlike a native one it may take `uses` effects that the root effect `std::wasm::Host`
provides (see below). Parameters and results must be
`bool` or integers of at most 64 bits, with two exceptions described below (text
parameters and a reply result). `usize` and `isize` have 32 bits on this target
and cross as an `i32`. Any other type, including `u256` and structs, is an error
that names the function and the type. Inside functions, structs,
tuples, enums, arrays, constants, `usize` and the dynamic arrays of `core::ptr` work.
Overflow, division by zero, a failed `assert!` and an index outside an array end the call
with Solidity `Panic(uint256)` data, and `assert!` with a message with `Error(string)` data,
as in a native test: the module passes the data to the import `__fe_revert(address, length)`.
The data of a constant code is a constant of the module; a module whose panic data must be
allocated imports `abort()` for a panic that finds no memory for it. `examples/wasm/host.mjs`
throws a `GuestRevert` that holds the data and what it says. A panic without data,
`core::panic()`, traps. Calls use a stack in the module's memory, and
a call that does not fit traps. The stack has 1 MiB unless `--wasm-stack-size <bytes>`
sets its size, which is rounded up so that the stack ends on a 64 KiB page boundary; the
option is an error with any other backend. Dynamic allocation comes from a heap that reuses
freed blocks and grows the memory without a limit of the module's own; an allocation
traps when the host refuses to grow it, and a fallible one returns `None`. EVM-only
instructions are not supported and are errors that name the function and the instruction.
The default output is `<out>/<name>.wasm`, named after the file or the ingot; `--emit ir`
writes `<out>/<name>.wasm.sona`, and `--emit wasm,ir` writes both. Whenever the module is
written, `<out>/<name>.manifest.json` is written with it. A workspace build writes one module
for each selected member with an `#[unsafe(export)]` function, and `--ingot <name>` selects one
member. `--contract` is an error. The manifest records the
module's file name, SHA-256 and size, its initial memory in pages, the imports (module,
name, WebAssembly parameter and result types), the exports (for the program's functions
the Fe parameter names and types, with `HostText` and `Reply` as named by `std::wasm`,
and the WebAssembly types they become), the version of the host contract, the
optimization level and the compiler version. It contains nothing that depends on the
machine, the time or the location of the sources. Two builds of one program with one
compiler give identical bytes for the module, its IR and its manifest, at every
optimization level (`examples/wasm/reproducible.sh` checks this).

An `extern` function that an export reaches becomes an import of the module `env`,
under the function's name; an `extern` function that nothing reaches is not imported.
Its parameters and result follow the rule for exports (`bool` and integers of at most
64 bits; pointers are not allowed). The host sees `bool` and integers of up to 32 bits
as an `i32` that holds the value zero-extended (an `i8` of -1 arrives as 255) and
ignores bits above the width in what it returns (a `bool` is the lowest bit); 64-bit
integers are `i64`. There is
no attribute for another module name yet. The module `std::wasm` declares host
operations as effects (`Log`, `Clock` and `Abort`) with two providers. The root
effect, `std::wasm::Host`, calls the imports `sys_wasm_log_i32`, `sys_wasm_log_u64`,
`sys_wasm_now_ms` and `sys_wasm_abort`: an export or a test receives its capabilities by
declaring them, as in `#[unsafe(export)] pub fn stamp() -> u64 uses (clock: mut Clock)`, and nothing else
can create one. `mock(now, step)` is Fe code that needs no host, provided with
`with (Clock = provider) { ... }`. If the host does not supply an import, the engine
refuses to instantiate the module and names it.

An export may also take `std::wasm::HostText` parameters and return a
`std::wasm::Reply`; nothing else beyond the scalars is accepted, and each other type is
an error that names it. A `HostText` is two `i32` parameters, the address and the length
in bytes of text that the host placed in the module's memory, valid for the call only.
A `Reply` is one `i64`: the tag in the low 32 bits and the payload in the high 32 bits,
where tag 0 is success with a value and any other tag is an error number of the contract
(the payload is then 0). A module with a `HostText` parameter also exports an allocator:
`alloc(size) -> address` returns zeroed memory, `arena_mark() -> address` reads the top of
the heap, and `arena_release(mark)` frees everything allocated at or above `mark` and clears it. A
host places the texts with `alloc`, makes the call, reads what it needs, and calls
`arena_release` with the mark it took first. The three names are then reserved. Safe Fe
code cannot make a `HostText`; only the host and the generated wrapper of the export do.

`std::wasm::files` is a contract built on these shapes, with five operations: `open(name)`
(the name is borrowed text), `size(handle)`, `read(handle, offset, buf)`, which places up to
`buf.len()` bytes from `offset` in `buf` and returns how many (0 at the end),
`read_byte(handle, index)` and `close(handle)`, which takes the handle by value, so the
compiler rejects a second use.
Each can fail with `NotFound` (1), `OutOfRange` (2) or `BadName` (3); no other number is
valid. `Host` provides `Files` by calling the imports `sys_wasm_files_open(addr, len)`, `sys_wasm_files_size`,
`sys_wasm_files_read(handle, offset, addr, len)`, `sys_wasm_files_read_byte` and
`sys_wasm_files_close`, which return a reply word (close
returns nothing), and `mock()` is Fe code that holds files in memory. The compiler does not
require a handle to be closed; the host counts the handles that stay open.

`Host` also provides the streams of `std::io` (`Stdout`, `Stderr`, `Stdin`, and `Stdio` for
all three), so an export or a test that declares `uses (out: mut Stdout)` prints with
`print!` and `println!`, and the same source builds for the native target. A stream has the
number of its POSIX descriptor (0, 1 or 2). `sys_wasm_stream_write(stream, addr, len)` offers
the host the bytes of the range; the host returns how many it took, and the module offers
the rest again. `sys_wasm_stream_read(stream, addr, len)` asks the host to place at most
`len` bytes of input in the range; the host returns how many it placed, and 0 at the end of
the input. A negative count says that the stream failed, and a print or a read then panics
with an `Error(string)` that names the stream.
`examples/wasm/host.mjs` keeps what a module wrote in `host.stdout` and `host.stderr`, passes
each write to the option `onWrite`, reads the input from the option `stdin`, and refuses a
range outside the memory and a stream number that the operation does not apply to. The module
`examples/wasm/host.mjs` is a host for Node with no dependencies: it supplies the imports,
places texts, decodes replies, and refuses a forged or closed handle, text outside the
memory or longer than 64 KiB, and an unknown error number, each with an error that names
the problem. The host also supplies the log, clock and abort imports of `std::wasm`, and
given the manifest of a module it refuses the module, naming the cause, when the SHA-256
differs, when the imports or exports differ from the manifest's, or when the host lacks an
import. `examples/wasm/lines.fe` and `examples/wasm/lines.mjs` are a small program and a
script that runs it, `examples/wasm/verify.mjs` checks a module against its manifest, and
`examples/wasm/README.md` describes the whole target.

The `metadata.json` artifact follows the Solidity Contract Metadata schema (`version: 1`), adapted to Fe. It is a complete, deterministic recompilation input: rebuilding with the same compiler version, `sources`, and `settings` reproduces the same bytecode. Its shape:

```
{
  "version": 1,
  "language": "Fe",
  "compiler": { "version": "<fe version>", "commit": "<full git commit hash, if available>" },
  "sources": {
    "<source path>": { "keccak256": "0x...", "content": "..." }, ...
  },
  "settings": {
    "compilationTarget": { "<source path>": "<contract path>" },
    "optimizer": { "level": "0|1|2|s" },
    "arithmetic": "checked|unchecked",
    "evmVersion": "osaka",
    "ingots": [
      {
        "name": "<ingot>", "version": "<semver>|null", "namespace": "<prefix>",
        "arithmetic": "checked|unchecked",
        "dependencies": { "<alias>": "<namespace|std|core>" }
      }, ...
    ]
  },
  "output": { "abi": [ ... ] }
}
```

`<source path>` is the file's path relative to its owning ingot root (e.g. `src/counter.fe`); for a
standalone `.fe` target, it is the file's basename. `<contract path>` is the contract's path inside
that file: its name, preceded by any inline modules (e.g. `Counter`, or `inner::Counter`). Unlike
the artifact name, it does not depend on other contracts or on how the file is built. `sources`
contains every `.fe` file of the contract's owning ingot **plus all transitive dependency
ingots**, the latter namespaced by the ingot's dependency alias (e.g. `mylib/src/lib.fe`). The
bundled `core` and `std` are excluded because they are pinned to `compiler.version` (a verifier
re-runs the same compiler, which ships them). `settings.ingots[]` records, per non-builtin ingot,
what a verifier needs to regenerate its `fe.toml` and `src/` layout.

The runtime code of every contract, including one written as `#[contract_init]` and
`#[contract_runtime]` functions, ends in the hash of its metadata, as solc's does: a CBOR map
`{ "ipfs": <hash>, "fe": <version> }`, followed by the map's length in two bytes. `<hash>` is the
IPFS CIDv0 multihash (`0x1220` and a SHA-256 digest) of the `<contract>.metadata.json` file, byte
for byte, as `ipfs add --only-hash` computes it; `<version>` is the compiler's major, minor and
patch version, one byte each. A verifier such as Sourcify takes a matching hash as proof that
the sources and settings are exactly the deployed ones, so any change to the metadata, even to a
comment in a source, changes the hash. The metadata does not need to be published to IPFS. The
hash is computed whether or not `--emit metadata` is given, and `fe test` deploys contracts with
the same trailer. A contract that deploys another holds the other's trailer too, inside the
other's code. `compiler.commit` is the full hash of the compiler's commit, so every build of a
commit records the same metadata; a compiler built without git history (and without
`FE_GIT_COMMIT` set) records none, and so differs from one that does.

The on-screen output is per-artifact:

```
Wrote <out>/<name>.bin
Wrote <out>/<name>.runtime.bin
```

Filenames are “sanitized” from contract names:

- Allowed: ASCII alphanumeric, `_`, `-`
- Other characters become `_`
- If the sanitized name is empty, it becomes `contract`

This sanitization is also what the workspace collision check uses.

### Rebuilding from metadata: `--from-metadata`

`fe build --from-metadata <PATH|->` rebuilds a contract from a `<Contract>.metadata.json`
recompilation input (as produced by `--emit metadata`) instead of a source tree. `-` reads the
JSON from stdin, so external toolchains can pipe a synthesized metadata document into a single
`fe build` invocation. All diagnostics go to stderr.

Behavior:

- The recorded project (all `sources`, one regenerated `fe.toml` per `settings.ingots[]` entry) is
  materialized into a temporary directory and built through the normal ingot build path; the
  bundled `std`/`core` are provided by the compiler.
- **Contract selection**: defaults to the contract recorded in `settings.compilationTarget`;
  `--contract <name>` overrides it.
- **Optimizer level**: defaults to `settings.optimizer.level`; an explicit `-O`/`--optimize` wins,
  with a warning on stderr that the rebuilt bytecode will not match the verified artifact.
- **Arithmetic**: the per-ingot effective `arithmetic` values from the metadata are applied via
  the regenerated `fe.toml` files (`dependency-arithmetic` is deliberately not re-applied; the
  metadata records post-forcing values).
- **Unsafe trust**: every regenerated dependency entry sets `allow_unsafe = true`. The recorded
  build already passed the trust check, and trust does not affect codegen.
- **Standalone targets**: metadata of a standalone `.fe` file (one ingot without a version, one
  source keyed by its file name) is rebuilt as that file, in a directory named after the recorded
  ingot. The rebuild then records the same metadata, so the code ends in the same metadata hash.
- **Version check**: if `compiler.version` differs from the running compiler, a warning is printed
  to stderr (no abort); exact bytecode reproduction is only guaranteed with the same version.
- **Output**: artifacts are selected with `--emit` as usual and written to `--out-dir`, which
  defaults to `./out` (relative to the current working directory, since there is no project
  directory to anchor to).

Errors (exit code 1): unreadable input, invalid JSON, `language != "Fe"`, missing `sources`, or a
missing/rootless `settings.ingots`. Combining `--from-metadata` with the `[path]` argument,
`--ingot`, `--standalone`, or `--report` is a CLI usage error (exit code 2).

### Standard JSON: `--standard-json`

`fe build --standard-json [FILE|-]` compiles a JSON input and prints a JSON output on stdout, in
the shape of `solc --standard-json` and `vyper --standard-json`. It reads the input from `FILE`,
or from stdin when `FILE` is omitted or `-`. Tools that drive solc or Vyper this way can drive
Fe the same way.

Input:

```json
{
  "language": "Fe",
  "sources": {
    "src/lib.fe": { "content": "..." },
    "mylib/src/lib.fe": { "content": "..." }
  },
  "settings": {
    "ingots": [
      { "name": "app", "version": "0.1.0", "namespace": "", "dependencies": { "mylib": "mylib" } },
      { "name": "mylib", "version": "1.0.0", "namespace": "mylib" }
    ],
    "optimizer": { "level": "s" },
    "compilationTarget": { "src/lib.fe": "Counter" },
    "outputSelection": { "*": { "*": ["abi", "evm.bytecode.object"] } }
  }
}
```

- `sources` and `settings` take the fields of `--emit metadata` output, so a
  `<Contract>.metadata.json` file is a valid input as it is (its `version`, `compiler` and
  `output` fields are ignored; a different `compiler.version` or `compiler.commit` gives a
  warning). The keys follow
  the metadata layout: root ingot files under `src/` (or a bare `<file>.fe`), dependency files
  under `<namespace>/src/`. Two keys may not name the same file (`lib.fe` and `src/lib.fe`). A
  source may carry `keccak256`, which must match its `content`.
- `settings.ingots` describes the ingots as in metadata: `name`, `version`, `namespace` (empty for
  the root ingot; a dependency may not use `src`, `std`, `core` or the namespace of another), `arithmetic` and
  `dependencies` (alias to namespace, with `std` and `core` for the builtin ingots). Without it,
  the sources form one root ingot named `main`, version `0.1.0`, with the arithmetic of
  `settings.arithmetic` if given.
- `settings.optimizer.level` is `"0"`, `"1"` (the default), `"2"` or `"s"`.
- `settings.compilationTarget` (`{ "<source path>": "<contract path>" }`) builds only that
  contract, from its module, as `--from-metadata` does. Without it, every contract of the root
  ingot is built, as `fe build` does. A root `main` function, which `fe build` writes as
  `main.bin`, is not output; a root ingot without contracts gives a warning.
- `settings.outputSelection` takes Solidity's shape (`{ file: { contract: [outputs] } }`) or
  Vyper's (`{ file: [outputs] }`), with `*` for any file, contract or output. Fe produces `abi`,
  `evm.bytecode.object`, `evm.bytecode.cborAuxdata`, `evm.deployedBytecode.object`,
  `evm.deployedBytecode.cborAuxdata` and `metadata`; a prefix such as `evm`
  (or `evm.*`) selects the outputs under it, and other outputs are left out. Without `outputSelection`, every
  output is produced.
- `settings.evmVersion` must be `"osaka"` if given. `settings.arithmetic` is informational, as in metadata; the per-ingot `arithmetic`
  decides. `dependencyArithmetic`, in `settings` and in an ingot, is accepted, as metadata of
  earlier compilers records it, but ignored: each ingot's `arithmetic` already includes it. Unknown keys, in `settings` and in its objects, are rejected; a setting that is
  `null` counts as omitted.

Output:

```json
{
  "compiler": "fe-26.7.0+commit.<hash>",
  "errors": [ ... ],
  "sources": { "mylib/src/lib.fe": { "id": 0 }, "src/lib.fe": { "id": 1 } },
  "contracts": {
    "src/lib.fe": {
      "Counter": {
        "abi": [ ... ],
        "evm": {
          "bytecode": { "object": "<hex>", "cborAuxdata": { ... } },
          "deployedBytecode": { "object": "<hex>", "cborAuxdata": { ... } }
        },
        "metadata": "<metadata JSON, as a string>"
      }
    }
  }
}
```

- `cborAuxdata` gives where the code holds metadata hashes, in Solar's shape: `{ "<source
  path>:<contract path>": [{ "offset": <byte offset>, "value": "0x<trailer>" }] }`, keyed by the
  contract whose metadata each trailer hashes (a dependency's source path carries its
  namespace). A contract that deploys another holds the other's trailer as well as its own.
- Contracts are keyed by source path and by their path in the file (e.g. `Counter`, or
  `inner::Counter`), so two files may declare contracts with the same name. Contracts of
  dependency ingots are not output.
- `metadata` is what `--emit metadata` writes for the contract in the materialized project,
  byte for byte, and the runtime code ends in its hash. It is a recompilation input for the same
  bytecode, but it is generated, not copied from the input: a bare source key becomes
  `src/<file>.fe` (unless the input is the metadata of a standalone target, which is built as
  `--from-metadata` builds it), and dependency namespaces are assigned from the ingot names. With
  the compiler
  that wrote it, a metadata file given as input comes back unchanged, so the bytecode, hash
  included, matches the original build.
- `errors` holds diagnostics and problems with the input, in Solidity's shape: `severity`
  (`error`, `warning` or `info`), `type`, `component`, `message`, `formattedMessage` (which
  starts with Fe's error code, such as `error[8-0000]`), and `sourceLocation` (`file` as a
  `sources` key, `start` and `end` as byte offsets) when the diagnostic points into a source.
  There is no `errorCode`, because solc consumers read it as a number. Compile errors leave
  `contracts` empty. When the ingots can't be resolved (for example a dependency cycle), the
  entry says so and the details go to stderr.
- The exit code is 0 whenever the output is written, including for compile errors and invalid
  input. Options that the input decides (`[path]`, `--contract`, `--optimize`, `--emit`,
  `--out-dir` and others) are a CLI usage error (exit code 2).

### Reports: `--report`

`fe build` can optionally write a `.tar.gz` debugging report (useful for sharing failures):

- `--report`: enable report generation.
- `--report-out <out>`: output path (default: `fe-build-report.tar.gz`).
- `--report-failed-only`: only write the report if `fe build` fails.

The build report is best-effort and includes:

- `inputs/`: the ingot or `.fe` file inputs (same rules as `fe check` / `fe test`).
- `artifacts/`: emitted Sonatina IR and bytecode artifacts (when available).
- `errors/`: best-effort captured errors/panics (if any).
- `meta/`: environment and tool metadata.

## `fe check`

Type-checks and analyzes Fe code (no bytecode output).

### Synopsis

```
fe check [--standalone] [--backend <backend>] [--dump-mir] [--report [--report-out <out>] [--report-failed-only]] [path]
```

If `path` is omitted, it defaults to `.`.

### Inputs

Same target resolution rules as `fe build`:

- `.fe` file, ingot directory, workspace root directory, or workspace member name.

### Workspace behavior

- `fe check <workspace-root>` checks all members in the workspace’s default selection.
  - If the workspace `fe.toml` sets `default-members`, only those member paths are checked.
  - Otherwise, all discovered members are checked.
- If the selection is empty, it prints a warning explaining why (no members configured, or configured paths don't exist on disk) and exits `0`.

### Dependency errors

When checking an ingot with dependencies, if downstream ingots have errors, `fe check` prints a summary line:

- `Error: Downstream ingot has errors`
- or `Error: Downstream ingots have errors`

Then, for each dependency with errors, it prints a short header (name/version when available) and its URL, followed by emitted diagnostics.

### Unsafe code in dependencies

A dependency's `unsafe` code may run only if the dependency is trusted. The ingots being checked
(and workspace members), `core` and `std` are trusted; a dependency is trusted when a trusted ingot
declares it with `allow_unsafe = true`:

```toml
[dependencies]
dep = { path = "../dep", allow_unsafe = true }
```

A trusted dependency's own `allow_unsafe` entries extend trust to its dependencies; an untrusted
one's grant nothing. Only use counts: an untrusted dependency's safe functions need no trust, and
`fe check`, `fe build` and `fe test` report an error (`16-0015`) only at a call in the checked
ingot's code that reaches an `unsafe` block or `unsafe fn` body of an untrusted dependency. A call
reaches what it runs: the functions it calls, the `StateIndex::locate` of a collection it indexes,
and the bodies of a contract it creates.

### Backend

`--backend` selects the target to check for, as for `fe build`. Without it, the check uses the
[project target](#project-target).
Integer widths, `size_of` and layouts depend on it: `usize` is 64 bits with `--backend native`.

### Optional outputs

- `--dump-mir`: prints MIR for the root module (only when there are no analysis errors).

### Reports: `--report`

`fe check` can optionally write a `.tar.gz` debugging report (useful for sharing failures):

- `--report`: enable report generation.
- `--report-out <out>`: output path (default: `fe-check-report.tar.gz`).
- `--report-failed-only`: only write the report if `fe check` fails.

The check report is analysis-only and includes:

- `inputs/`: the ingot or `.fe` file inputs.
- `errors/`: diagnostics output (when available).
- `artifacts/`: MIR dump (when available).
- `meta/`: environment and tool metadata.

## `fe tree`

Prints the ingot dependency tree.

### Synopsis

```
fe tree [path]
```

If `path` is omitted, it defaults to `.`.

### Inputs

`fe tree` accepts:

- a directory path (ingot root or workspace root),
- a workspace member name (when run from inside a workspace).

Unlike `build`/`check`, `fe tree` does not take a `.fe` file target.

### Output format

The tree output is a text tree using `├──`/`└──` connectors.

Annotations:

- Cycle closures are labeled with ` [cycle]`.
- Local → remote edges are labeled with ` [remote]`.
- Nodes that are part of a cycle are rendered in red via ANSI escape codes.
  - This respects `--color` (and `NO_COLOR` in `auto` mode).

### Workspace roots

When the target is a workspace root, `fe tree` prints a separate tree per member, each preceded by:

```
== <member name> ==
```

### Diagnostics and exit status

If `fe tree` prints any `Error:` diagnostics (including ingot initialization diagnostics like dependency cycles), it exits `1`.

Even when it exits `1`, it still prints the dependency tree for the target (best-effort).

## `fe fmt`

Formats Fe source code.

### Synopsis

```
fe fmt [path] [--check]
```

### Inputs

- If `path` is a file: formats that single file.
- If `path` is a directory: formats all `.fe` files under that directory (recursive).
- If `path` is omitted: finds the current project root (via `fe.toml`) and formats all `.fe` files under `<root>/src`.

### `--check`

- Does not write changes.
- Prints a unified diff for each file that would change.
- Exits `1` if any files are unformatted (or if IO errors occur).

## `fe test`

Runs Fe tests via the test harness (revm-based execution).

### Synopsis

```
fe test [--backend <sonatina|native|wasm>] [--filter <pattern>] [--jobs <n>] [--grouped] [--show-logs] [--optimize <level>] [--trace-evm] [--trace-evm-keep <n>] [--trace-evm-stack-n <n>] [--debug-dir <dir>] [--report [--report-out <out>]] [--report-dir <dir> [--report-failed-only]] [--call-trace] [path]...
```

### Inputs

- Zero or more paths (files or directories).
- Supports glob patterns (e.g. `crates/fe/tests/fixtures/fe_test/*.fe`).
- When omitted, defaults to the current project root (like `cargo test`).

### Discovery and filtering

- Tests are functions marked with a `#[test]` attribute.
- `--filter <pattern>` is a substring match against the test’s name.

### Execution

- `--jobs <n>` controls how many suites run in parallel (`0` = auto).
- By default, parallel execution uses per-test jobs after suite discovery.
- `--grouped` keeps suite-by-suite execution (each worker runs whole suites).

### Debugging

- `--trace-evm`, `--trace-evm-keep`, `--trace-evm-stack-n` enable EVM opcode tracing.
- `--debug-dir <dir>` writes debug outputs (traces) into a directory.
- `--call-trace` prints a normalized call trace for each test.

### Output

- Per-test output is `PASS  [<seconds>s] <name>` / `FAIL  [<seconds>s] <name>` (colored).
- In multi-input runs, output is tabular: `<status> <suite> <message>`, with suite names colored magenta.
- Progress/status labels include `COMPILING`, `READY` (blue), `PASS` (green), `FAIL` (red), and `ERROR` (red).
- `--show-logs` prints EVM logs (when available).
- A summary is printed if at least one test ran.
- If a suite has no tests, it prints `Warning: No tests found in <path>` and continues (exit code is still `0` if there are no failures elsewhere).

### Backends: `--backend`

- `sonatina` (the default) runs tests on the EVM. The selected tests of a suite (a file, or
  every module of an ingot) are compiled into one contract, so code that several tests use is
  compiled once. The contract is deployed once, and each test runs as a call to it in an EVM
  of its own that starts from that deployment. The calldata of the call is a 4-byte selector
  that names the test, so a test that reads its own input (`evm.input()`) sees those 4 bytes.
  A test's code, and so its gas use, depends on the other selected tests, and therefore on
  `--filter`.
- `native` (with the `cranelift` feature) runs each test as a host process.
- `wasm` (with the `wasm` feature) builds the tests of a suite into one WebAssembly module
  and runs each in its own Node.js process (version 20 or later; `node` must be on `PATH`, and
  the run ends with an error if it is not). The host is `examples/wasm/host.mjs`: it
  answers the `Log`, `Clock`, `Abort` and `Files` operations of `std::wasm` (there are no
  files) and the streams of `std::io` (the standard input is empty). A test passes if it
  returns. A failed test shows the numbers it logged and what it wrote to standard output
  and standard error. A failed assertion, an overflow, a division by zero, an index
  outside an array and a revert with data fail the test with `Test reverted: 0x…` and what
  the data says, unless `#[test(should_revert)]` expected it; a panic without data fails it
  with `trap: unreachable`; a call of `abort` fails it with the code; a call that breaks the host contract fails it with the host's
  message. A test that uses something the backend cannot build (an EVM built-in,
  `balance`) fails with `cannot build <name> for WebAssembly` and the
  reason; no test is skipped silently. A test that runs for more than 60 seconds fails,
  and so does one that writes more than 1 MiB to its standard output and standard error
  together. `--native-timeout-secs <seconds>` (1 to 3600) and `--native-output-limit-kib
  <kib>` (1 to 16384) set these limits, as they do for `--backend native`; they are
  errors with the `sonatina` backend. `--emit ir` writes
  `<suite>.wasm.<test>.test.sona` for each test, where `<test>` is its path below the root
  module with `.` between the names (`inner.first`). `--show-logs`, the tracing options,
  `--debug-dir`, `--emit rmir`, `--report` and `--report-dir` are errors with this backend.

### Reports: `--report` and `--report-dir`

- `--report` writes a single `.tar.gz` report (default output: `fe-test-report.tar.gz`).
- `--report-dir <dir>` writes one `.tar.gz` report per input suite into `<dir>` (useful with globs).
- `--report-failed-only` only writes per-suite reports for failing suites (requires `--report-dir`).

Optimization flags:

- Optimization is controlled by `--optimize <level>` / `-O <level>`.
- Supported levels are `0`, `s`, `1`, and `2`.

## `fe new`

Creates a new ingot or workspace layout.

### Synopsis

```
fe new [--workspace] [--name <name>] [--version <version>] <path>
```

### Behavior

- `fe new <path>` creates an ingot:
  - `<path>/fe.toml` (ingot config)
  - `<path>/src/lib.fe` (conventional root module; missing `src/lib.fe` is treated as an empty root module)
- `fe new --workspace <path>` creates a workspace root with `<path>/fe.toml`.

Safety checks:

- Refuses to overwrite an existing `fe.toml` or `src/lib.fe`.
- Errors if the target path exists and is a file.

Workspace suggestion:

- After creating an ingot, if an enclosing workspace is detected, `fe new` may print a suggestion to add the ingot path to the workspace’s `members` (or `members.main` for grouped configs).
- If workspace member discovery fails, it prints a warning:

```
Warning: failed to check workspace members: <details>
```

## `fe completion`

Generates shell completion scripts for `fe`.

### Synopsis

```
fe completion <shell>
```

This writes the completion script to **stdout**. Supported shells are determined by `clap_complete` (commonly: `bash`, `zsh`, `fish`, `powershell`, `elvish`).

## `fe lsif`

Generates an LSIF index for code navigation.

### Synopsis

```
fe lsif [-o, --output <path>] [path]
```

- If `path` is omitted, it defaults to `.`.
- If `--output` is omitted, the index is written to **stdout**.

## `fe scip`

Generates a SCIP index for code navigation.

### Synopsis

```
fe scip [-o, --output <path>] [path]
```

- If `path` is omitted, it defaults to `.`.
- `--output` defaults to `index.scip`.
