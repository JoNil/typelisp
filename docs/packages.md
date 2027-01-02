# Packages

This page describes package manifests, dependency resolution, lockfiles, and package builds.

## Creating a package

Run `typelisp new hello-app`, then
`typelisp run --manifest-path hello-app/typelisp.pkg`. The generated binary
prints `Hello, TypeLisp!`; `typelisp test --manifest-path
hello-app/typelisp.pkg` runs its included `answer-is-42` inline test. The
generated `.gitignore` keeps package build output out of version control.

Use `new [options] <destination>` to create a project in a new or empty
directory. Its parent must exist. The last path component supplies the package
name. Pass `--name <name>` to choose a different name, for example when the
destination contains spaces. Names accept ASCII letters, digits, hyphens and
underscores. The first character cannot be a hyphen, and Windows device names
such as `NUL` and `COM1` are reserved on both hosts.

```sh
typelisp new "projects/math tools" --name math-tools --lib --layout flat --readme --license 0BSD --ci github --dry-run
```

Destination paths use the host's separators and must round-trip through UTF-8
path events. On Linux, a backslash is part of the filename. Use `--name` when
the destination's final component is unsuitable as a package name.

Remove `--dry-run` to create the files. Use `init [options] <name>` or
`init [options] --name <name>` to add a project in the current directory.
Existing unrelated files and a regular `.gitignore` are preserved.

| Option | Generated project |
| --- | --- |
| `--lib` | Static library with a `lib.tl` entry. The default executable uses `main.tl`. |
| `--layout src\|flat` | Put the entry in `src/` (default) or beside `typelisp.pkg`. |
| `--lint-policy` | Add `(lint (rule redundant-begin deny))` to the manifest. Inspect its project origin with `typelisp config show --lint`. |
| `--no-tests` | Omit the sample inline test. |
| `--readme` | Write a README with the entry path and local project commands. |
| `--license <id>` | Write a `LICENSE` file for an SPDX license identifier (full text for `0BSD`, `MIT`, `Apache-2.0`, `BSD-2-Clause`, `BSD-3-Clause`, `ISC`, and `Unlicense`, or an `SPDX-License-Identifier` header for any other valid SPDX identifier). Omit the option to leave licensing to the author. |
| `--ci github` | Add a GitHub Actions workflow for Linux and Windows that runs `typelisp` from `PATH` (`check`, `test`, `fmt --check`, `lint --check`, and `build`). |
| `--dry-run` | Check for conflicts and list each file that would be written, in publication order. |
| `--message-format json` | Emit one NDJSON record per planned or published file and a final command status. |

Project creation works offline. Generated manifests inherit the usual build
settings, and the sample source uses the standard formatter and lint defaults.

Both commands check all planned paths before writing and create files
exclusively through retained directory handles. Before publishing the manifest,
the command verifies that each directory still names the one it opened. If creation
stops partway, change into the destination and run `typelisp init <name> --resume` with the original
template options. Add `--dry-run` first to inspect the missing files. Resume
reuses byte-identical template files and an existing regular `.gitignore`.
Check a preserved `.gitignore` if creation stopped while writing it.
If another file differs, inspect it and move it aside before retrying. This also
covers an interruption while a single file is being written.

## Cross-compilation

From Linux, build a Win64 console executable with
`typelisp build app.tl --target windows-x86_64 -o app.exe`.
From Windows, build a Linux x86-64 executable with
`typelisp build app.tl --target linux-x86_64 -o app`.
Use `typelisp build --manifest-path typelisp.pkg --target <target>` for packages.
Package libraries use the target's archive format (`.lib` for Win64 and
`.a` for Linux). Run the resulting executable on its target OS. After
copying an ELF executable from Windows to Linux, set its mode with
`chmod +x app` if needed.

Eligible closed builds, with or without `--debug`, use TypeLisp's assembler
and static linker.
They require no Clang, GNU `ld`, `lld-link`, MinGW, or Windows SDK. On
Windows, the ELF route accepts at most one archive. A package executable
can link one compiler-built dependency archive with source stdlib. A package
archive plus a separate prebuilt stdlib archive, or multiple package
archives, requires an external linker for Linux. Builds with native link
options also require a linker for the target.

Set `--sysroot <dir>` to require a valid bundle for the target under
`<dir>/lib/<triple>/`. Automatic discovery uses `TYPELISP_SYSROOT` if set,
or looks beside the compiler and one directory above. An automatic install
with only the host target falls back to stdlib source for a foreign target.
The compiler supplies the embedded source outside a checkout, with the usual
source import and stdlib root rules. A discovered target directory goes
through bundle validation. Set `--no-prebuilt-stdlib` or
`TYPELISP_SYSROOT=none` to select source explicitly. An explicit `--sysroot`
takes precedence over the environment.

## Package manifests

Local packages are described by a std-only S-expression manifest named
`typelisp.pkg`:

```lisp
(package
  (name "my-app")
  (version "0.1.0")
  (kind bin)
  (dependencies
    (math "../math")
    (lint (github "JoNil-Botta/typelisp-lint" (rev "0123456789abcdef0123456789abcdef01234567")))
    (util (git "https://git.example.com/team/mono.git" (tag "v1.0.0") (subdir "packages/util"))))
  (link
    (libraries "raylib")
    (search-paths "vendor/raylib/lib")
    (linux-libraries "GL" "m" "pthread" "dl" "rt" "X11")
    (windows-libraries "opengl32" "gdi32" "winmm" "shell32" "user32")))
```

`typelisp build [--manifest-path <typelisp.pkg>]` resolves `entry` relative
to the manifest directory and writes package artifacts under
`target/<profile>/`. The runtime side is a
target-specific executable or static archive. The compile-time side is the
build-host image `<name>.tlci`, beside the runtime artifact but independent of
its selected runtime target. `kind "bin"` builds the executable; `kind
"staticlib"` builds the archive. When both are omitted, `bin` is inferred from
`src/main.tl` and `staticlib` from `src/lib.tl`.
A library built as a dependency writes its archive to `target/<profile>/deps/`
instead, for the `bin` that links it; `typelisp metadata` reports that path. Link
only a root build's archive into a C program.
A library archive built as the `build` root also carries the source stdlib code
it calls (`--no-prebuilt-stdlib`). With the prebuilt stdlib, a C consumer links
`<sysroot>/lib/<target>/libstdlib.a` after it (`libstdlib-s.a` for `-Os`), as a
`bin` does.

Package `build`, `run`, `check`, `test`, `lint`, and `doc` accept
`--profile dev|release`. `--release` is shorthand for `--profile release`.

| Profile | Default optimization | Debug info | Package and dependency artifacts |
| --- | --- | --- | --- |
| `dev` (default) | `0` | Off | `target/dev/` |
| `release` | `2` | Off | `target/release/` |

The package graph uses one target and one profile. The target defaults to the
host. Without a backend override, the compiler uses `sse2` or `scalar` for
size optimization. User cfgs and configured stdlib roots default to empty lists.
The selected profile controls the artifact directory for every dependency.
Local HTML documentation goes into `target/doc/`. Package `clean` enumerates
all profile directories under `target/` (preserving `target/doc/` and
`target/typelisp/`), removes only exact package-owned records, views, and
non-active private stages, and reclaims `.generations/<64-hex>` entries only
when unreachable from every surviving `.generation` record.

### Libraries in C programs

A library with a C export initializes its globals before the C program's `main`:
the archive holds a constructor that runs with the image, ahead of ordinary C
and C++ constructors. Nothing needs to be called. On Windows the program must
link the C runtime, which runs that constructor. On Linux a library with globals
to initialize needs a program linked with glibc and its normal startup code;
with musl, `-nostartfiles` or `-nostdlib` the link fails. A shared library
linked that way fails when it is loaded instead. On Linux, reading the program
arguments (`stdlib.args`, `io.arg-count`) needs the constructor, so a library
with no global to initialize fails to link on `__tl_argc`. With the prebuilt
stdlib that holds for any use of `stdlib.io`, even `io.println`. On Windows
the sysroot runtime reads the C runtime's arguments before library initializers
run, even if the library has no globals. When a host such as `wmain` supplies
only wide arguments, the library receives a UTF-8 copy of each argument.
The host keeps its original arguments. Allocation or conversion failure exits
with code 134. A `bin` that links the library still initializes each global once.

On Linux and Windows an exported function may allocate on any thread,
including one that C created, and needs no setup call. **On short-lived C
threads, wrap temporary allocations in `with-scratch` or `with-arena`.** The
default arena survives thread exit on both platforms. Return a scalar or
copy the result into the caller's memory before leaving the scope.

```lisp
(import stdlib.str_cat as sc)
(import stdlib.string)

(define (label-length [n : i64])
  (:export-symbol "label_length") : i64
  (with-scratch
    (string.string-length (& (sc.str-cat "item " (string.int->string n))))))
```

Everything the call allocated is then freed when it returns. The limits:

- Memory that an export allocates without such a scope belongs to the calling
  thread's default arena and normally lasts for the life of the program
  ([#12600](https://github.com/JoNil/typelisp/issues/12600)). On Linux a million
  calls that each built two short strings grew a program by 23 MiB, and by
  less than 0.1 MiB with `with-scratch`. On Linux each exited thread that
  allocated without a scope left about 4 KiB of memory and 64 MiB of reserved
  address space. Threads that allocated only inside a scope left no measurable
  growth.
- On Linux a thread that the library itself starts has no C thread-local data. A C
  function called on such a thread must not use `errno` or a `__thread`
  variable; many functions of the C library set `errno`.
- A library that allocates needs `libstdlib.a` (`libstdlib-s.a` for `-Os`) after
  it on both stdlib routes, because that holds the allocator. Without it the link fails on an undefined
  `tl_` symbol.
- A C shared library (`.so`) that contains a library that allocates does not
  link. One that does not allocate links with `-Wl,-Bsymbolic` or
  `-Wl,--exclude-libs,ALL`, and then works when a program links it or opens it
  with `dlopen`.
- On Windows link the same sysroot archive for program arguments. For example,
  `clang main.c example.lib libstdlib.a -o example.exe` uses the normal C
  startup code. The library stores the current arena in Windows fiber-local
  storage and leaves the host's arbitrary-user pointer alone.
- Libraries linked into one C program need distinct package names: each static
  archive embeds a package identity guard symbol (`__tl_pkg_id_<package>`, and
  `__tl_stdlib_id_<module>` for `--no-prebuilt-stdlib` providers), so linking
  two different builds of the same package name fails with a duplicate
  `__tl_pkg_id_<package>` definition instead of silently sharing code and
  initializers. To link both into one C program, rename one package in its
  `typelisp.pkg` and rebuild (or keep both libraries on the same package build
  or prebuilt stdlib).

### Build settings

```lisp
(package
  (name "my-app")
  (version "0.1.0")
  (target linux-x86_64)
  (cfg "logging")
  (stdlib-root "vendor/stdlib")
  (profile dev (opt-level 1) (debug true))
  (profile release (opt-level s) (backend-mode scalar))
  (target-settings windows-x86_64
    (cfg "win-console")
    (stdlib-root "vendor/windows-stdlib")))
```

| Field | Scope | Values |
| --- | --- | --- |
| `target` | Package | The symbol `linux-x86_64` or `windows-x86_64` |
| `opt-level` | `profile dev` or `profile release` | The integer `0`, `1`, or `2`, or the symbol `s` |
| `debug` | Profile | The symbol `true` or `false` |
| `backend-mode` | Profile | The symbol `scalar`, `sse2`, `avx2`, or `avx512` |
| `cfg` | Package or `target-settings <target>` | One or more non-empty cfg name strings |
| `stdlib-root` | Package or target settings | One or more non-empty directory strings |

A manifest can declare each field once per scope, each named profile once,
and each target settings section once. The compiler derives the platform cfgs
and `compiler-backtrace` from target and debug settings. These cfg names are
reserved in manifests. CLI and editor cfgs may repeat aliases of the selected
target. An alias of the other target is rejected after resolving target
precedence.

`--target` takes precedence over the root package's `target`. A dependency's
`target` is its default when built as a root. Each node in the graph applies
its own settings for the selected target and profile. An explicit `--opt-level`
(or `-Os`), `--backend-mode`, or `--debug` overrides the corresponding profile
setting on each node. `--debug` enables debug info.

Cfgs and stdlib roots are additive. The compiler keeps the first occurrence
in CLI, target-specific, then package-wide order. Relative manifest paths
resolve from the declaring manifest directory. Relative CLI paths resolve from
the invocation directory.

Only the root package chooses the stdlib. Its `stdlib-root` settings and
`--stdlib-root` apply to every package in the graph. When one of these roots
overrides a bundled module, the whole graph builds as under
`--no-prebuilt-stdlib`. A dependency whose manifest sets `stdlib-root`, for any
target, is an error (E0404). A library may set it to build, check and test
itself as the root, but no application can then depend on that library.
`typelisp tree`, `typelisp config show` and `typelisp test --list` do not check
this rule. `typelisp expand --dependency-macros-from-source` applies it only to
a dependency that a loaded source imports.

A `stdlib.<name>` import resolves to one source for the whole load, whatever
the importer and the import order. The order is `--stdlib-root`, then the root
package's `stdlib-root`, then `TYPELISP_STDLIB_ROOT`, then the embedded stdlib.
This holds for package and single-file commands alike.

A `stdlib/` directory that nothing names is ignored, whether it lies in the
working directory, beside the entry file or in the package. That includes an
edited copy of a bundled module such as `stdlib/string.tl`: the build uses the
bundled one without a message. A module that only such a directory holds fails
with E0301. To use the directory, name it with one of the three settings above.
A root that is not a readable directory is an error too. Naming a directory as a
root gives all its files the rights of stdlib source, so name only a directory
you trust as your stdlib. A dependency below the root gets no such rights and
supplies no stdlib module, unless you name its own directory as a root.

The language server takes the root from the same three settings. It reads a
manifest only in the opened folder or below it. To see your edits to the stdlib
in a TypeLisp checkout, name the checkout's `stdlib`: otherwise the editor shows
the bundled one.

A root may lie inside the package under any name. A bundled module that the
build reads from there is a stdlib module for `check`, `build`, `run` and
`test`. Another module in the root is importable as `stdlib.<name>`, but counts
as package source: `typelisp test` runs its tests as a file of the package, and
a command that names the file cannot refer to it as `stdlib.<name>` inside it.
A root that holds `core_macros.tl` is a whole stdlib, and all its modules are
stdlib modules.
Checking a stdlib file by name reads that file. When no root supplies the module,
the file `stdlib/<name>.tl` is then also the `stdlib.<name>` its importers get,
and an error when a root supplies another file as that module.
`typelisp test` on an unchanged copy of one of the files that every program loads
(`runtime.tl`, `core_macros.tl`, `comptime.tl` or `clone.tl` in `stdlib/`) needs a
root that supplies it, also when the file belongs to a package: run
`typelisp test stdlib/core_macros.tl --stdlib-root stdlib`.

A static library archives code from its package source set. When one of its
runtime references uses a custom module outside that source set, the consuming
executable needs a linked definition for the referenced symbol. The `link`
section merges its common and platform-specific inputs in the native-link
order described below.

The compiler resolves package settings using the selected profile and graph
target. The effective target, backend, optimization level, stdlib roots,
cfgs, debug mode, and artifact profile are typed values. The resolver records
the supplying layer separately, including the first contributing layer for
each merged cfg or root. The language server uses this resolver for documents
under its workspace roots, with explicit editor target and cfg options taking
the same precedence as CLI options.

### Explain build configuration

Run `typelisp config show` from a package directory or any of its
subdirectories. It explains the settings that `typelisp build` would use.
Pass `--manifest-path <typelisp.pkg>` to select a package explicitly, or pass
a source file to explain a standalone source build. Build flags such as
`--release`, `--target` and `--opt-level` select the same settings as in
`build`. The command reads the selected manifest and its native link
declarations. Dependency fetching, source compilation and linking happen
when you run `build`.

Use `--verbose` to see overridden defaults, profile values superseded by
CLI flags and duplicate declarations dropped during merging. With
`--format json`, schema version 1 emits a document with `schema_version`,
`command`, `context` and an ordered `settings` array. Every record has a
`key`, a typed `value`, an `origin` layer and a human-readable `reason`.
List settings repeat their key for each contributed value and have an empty
array value when no entries are configured. With `--verbose` the document
also includes a `shadowed` array in the same record format. Stdlib roots are
shown as the paths the loader uses on this machine. Native tool rows identify
the selected target default, toolchain discovery, environment override or
selected toolchain profile
(`cli` for `--toolchain-profile`, `user` for `toolchain select`).
The in-process assemblers and archive producers have a `builtin` origin.
Both formats replace executable selections, configuration values taken from
the environment, credential-bearing URLs and raw linker arguments with
`<redacted>`. Unrelated environment variables are outside the configuration
input set.

### Toolchain profiles

`typelisp toolchain` discovers or imports native C/SDK toolchains into sealed
profiles stored under `toolchain-profiles` beside the
[machine-local preferences](#machine-local-preferences). Run
`typelisp toolchain --help` for the complete option list.

- `discover-linux --driver <path> --dialect <gcc|clang> --scratch <dir> --runtime-floor <ver> [--profile-id <id>] [--out-dir <dir>] [--store] [--select <mode>]`: probes one GCC or Clang driver in a clean environment inside `--scratch` without running driver link commands; `--runtime-floor` declares the target libc floor (`MAJOR.MINOR[.PATCH]`).
- `import-windows --vc-lib <dir> --ucrt-lib <dir> --um-lib <dir> --linker <path> --archiver <path> --toolset-version <v> --sdk-version <v> [options]`: pins explicit x64 VC/UCRT/UM library roots and regular tool files (`--compiler`, `--assembler`, `--family <msvc|llvm>`, `--crt-modes <md,mdd,mt,mtd>`, `--profile-id <id>`, `--store`, `--select <mode>`) without executing tools.
- `discover-windows (--vs-root <dir> | --vswhere <path> --scratch <dir>) [--sdk-root <dir>] [options]`: derives Windows library roots and tools from one Visual Studio installation and SDK root (optional on Windows, where it queries `KitsRoot10` across the 64-bit and 32-bit views through a System32-verified `advapi32.dll` load; supports `--instance <id|path>`, `--prerelease`, `--arch <x64>`, `--probe-crt`, `--family`, `--toolset-version`, `--sdk-version`, `--crt-modes`, `--profile-id`, `--store`, `--select <mode>`).
- `show [--machine] [--local]`: lists stored profiles in byte order (`--machine` emits version-1 JSON; local root bindings stay redacted unless `--local`).
- `select (<id> | --clear <linux|windows>)`: selects a stored profile (`<profile-id>.<mode>`) for builds of its target, or clears that target's selection.

Saving (`--store`) does not select a profile for builds; pass `--select <mode>`
with `--store`, run `typelisp toolchain select <id>`, or override one command
with `build`/`run`/`test --toolchain-profile <id>`. Under a selected profile,
sealed files are revalidated before first tool use and `CC`,
`TYPELISP_LINUX_CC`, `TYPELISP_WINDOWS_LINK`, `PATH`, `LIB`/`LIBRARY_PATH`,
and MSVC discovery are ignored; reimport and reselect after moving or updating
a toolchain.

```sh
mkdir -p "$PWD/probes"
typelisp toolchain discover-linux --driver /usr/bin/gcc --dialect gcc \
  --scratch "$PWD/probes" --runtime-floor 2.17 --profile-id workstation \
  --store --select dyn-nonpie
typelisp toolchain show
typelisp build app.tl --link-lib m
typelisp toolchain select --clear linux
```

### Explain lint configuration

Run `typelisp config show --lint` to see effective rule levels in registry order,
the baseline binding, and legacy `--check` enforcement. Use `--format json` for
the versioned lint settings document. A manifest-origin row includes the
declaring path relative to the owning package and a 1-based, end-exclusive span.

```lisp
(package
  (name "sample")
  (version "1")
  (lint (group style warn) (rule redundant-begin forbid)
        (baseline check "lint-debt.jsonl"))
  (profile release (lint (rule nested-let deny)))
  (target-settings windows-x86_64 (lint (rule nested-let warn))))
```

Project assignments apply first, then the selected profile, then the selected
target. Within each layer, a rule overrides its groups. Levels are `allow`,
`warn`, `deny`, and `forbid`. Lowering a forbidden rule is an error. The legacy
staged lint flags set a warning floor in the CLI layer. Package declarations
belong to the package that owns the source.

Use `(baseline disabled)` or `(baseline MODE "path")`, with mode `check`,
`ratchet`, or `generate`. Check reports stale entries and ratchet fails on
them. Both require an existing baseline. Generate selects canonical baseline
output. Relative paths bind to the directory of the declaring manifest.
`config show` leaves the baseline file untouched. See
[SPEC.md §10](../SPEC.md) for the `typelisp lint` baseline flags and exit
status.

### Machine-local preferences

On Linux, use `$XDG_CONFIG_HOME/typelisp/config.json`. When
`XDG_CONFIG_HOME` is unset, empty or relative, use
`$HOME/.config/typelisp/config.json`. On Windows, use
`%APPDATA%/typelisp/config.json`. The file is optional. A present file must
be a JSON object with `"version": 1`. The other fields are optional.

```json
{
  "version": 1,
  "jobs": 4,
  "colour": "always",
  "verbosity": "quiet",
  "cache-dir": "cache"
}
```

| Key | Values and effect |
| --- | --- |
| `jobs` | Positive integer. Use `1` for an in-process serial dependency build. Higher values cap the number of concurrent dependency workers. By default a pass schedules every ready dependency. |
| `colour` | `never` (default) or `always`. Controls ANSI colour on human source diagnostic severity labels. |
| `verbosity` | `normal` (default) or `quiet`. Quiet builds suppress artifact status messages and still print errors. |
| `cache-dir` | Directory for commit-pinned package checkouts. Relative paths resolve from the user file. Each project has its own subdirectory. The default cache is `target/typelisp/cache/packages/v2` within the project. |
| `github-refs-origin` | Trusted mirror for GitHub ref lookups and checkouts. The default is `https://github.com`. Use an HTTPS origin with an optional port and no credentials, path, query or fragment. Plain HTTP is accepted only for `127.0.0.1` or `[::1]`. |
| `git-loopback-http` | Boolean (default `false`). Machine-local opt-in for plain `http://` `(git ...)` remotes pointing strictly to literal loopback IPs `127.0.0.1` or `[::1]` (intended for local test fixtures; `http://localhost` is always rejected). |

Keep target, profiles, cfgs and other code-affecting settings in
`typelisp.pkg`. The user file accepts only the keys listed above and its
version field. Explicit build flags retain precedence over project defaults.

Git `rev` pins (in both `(git ...)` and `(github ...)`) must be full lowercase
hexadecimal object IDs (40 digits for SHA-1, or 64 for SHA-256). Use `tag` or
`branch` for a named ref. Lock commits use the same format. General Git remotes
use `(git "URL" (rev|tag|branch "V") [(subdir "P")])`, and `(github "owner/repo"
(rev|tag|branch "V") [(subdir "P")])` stays shorthand for GitHub repositories.
Remote URLs require `https://` (plain `http://` is accepted only for literal
loopback IPs `127.0.0.1` or `[::1]` when the machine-local `config.json`
explicitly sets `"git-loopback-http": true`; `http://localhost` is always
rejected), must not contain credentials (`userinfo@`), query strings, or
fragments, and are normalized deterministically: lowercase scheme and host,
`:443` stripped for `https` (non-default ports preserved), dot segments
(`.`/`..`), empty segments, `.git` segments, backslashes, and control
characters rejected, and a canonical `.git` suffix ensured. An active checkout is
fetched natively over smart HTTP(S), with platform trust, no redirects and no
credentials. TypeLisp runs no host
Git and reads no Git configuration. It prefers smart HTTP protocol v2 with
`ls-refs` and accepts v0/v1 with the `# service=git-upload-pack` preamble when
v2 is unavailable; other protocol versions are rejected. It requests the exact
pinned or listed object and requests depth one when supported. On v0/v1, an
unadvertised exact `rev` requires `allow-tip-sha1-in-want` or
`allow-reachable-sha1-in-want` (`allow-any-sha1-in-want` alone is rejected).
A server may refuse an unadvertised commit: TypeLisp then fails without
retrying, weakening the request or falling back. The fetched pack must be
self-contained (thin packs with external `REF_DELTA` bases are rejected; no
alternates, local object reuse or incremental fetches are used) and is verified
as that commit before its tree is written.

Optional `(subdir "P")` selects a package located at `<checkout>/<P>/typelisp.pkg`
inside the repository while keeping full checkout verification, committed
inventory verification of native link search paths and Windows resources, and
confinement over `<checkout>/<P>` (forbidding `..` escapes out of `P` and any
derived `target/` directory). `P` must be a clean relative POSIX path with no
leading or trailing `/`, no empty segments, no `.` or `..`, no `\`, no `:`, no
`.git` segment, and no control characters. `typelisp.lock` (version 2) stores an
optional `(subdir "P")` field when present and omits it otherwise.

Only directory (`040000`), regular file (`100644`) and executable file
(`100755`) tree entries are supported. Submodules/gitlinks (`160000`), symlinks
(`120000`), and other special tree modes are rejected. Git LFS, smudge/clean
filters, `.gitattributes` line-ending conversions, authentication/private
repositories and SSH remotes are unsupported; committed bytes are checked out
verbatim.

Discovery, acquisition, the lock and cache metadata use the same normalized
remote URL identity (for GitHub, `https://github.com/owner/repo.git`). String
sources can omit the `.git` suffix. Both clean spellings expose the same
artifact paths on a cache hit. A query before the pin triggers path redaction
in events and is discarded before acquisition. For `(github ...)`, owner and
repository are single ASCII components containing letters, digits, dots,
hyphens or underscores; empty components, `.` and `..` are rejected. A
configured `github-refs-origin` mirror changes only the transport origin for
GitHub remotes; non-GitHub `(git ...)` remotes connect directly to their own
normalized origin.

An active checkout can take longer than ten minutes. It times out after
600 seconds without progress across connection setup, transfer, verification
and staging. Successful connections, transferred HTTP bytes, completed fetch
phases and progress through the tree renew that interval. Waiting for a
socket or checking for cancellation does not renew it. Shorter connection
phase deadlines and the existing byte and work limits still apply.

Valid complete cache hits require no Git process or network access.
Before reading package
inputs, TypeLisp checks the stored commit object and inventory against the
locked ID, then verifies the checkout's names, file contents, and Git mode
intent. Git line-ending or filter conversions that change committed bytes are
rejected.

Cache bookkeeping is outside the inventory. Before each publication attempt,
the checkout must match the inventory even under the root `target/`
directory, and a root `.git` is rejected. Only a cache hit ignores a root
`.git`, which entries published by host Git in older releases contain. TypeLisp exclusively creates the four proof
files in the staging directory and checks their identities under the slot
lock before publication. TypeLisp exclusively creates the tracked checkout
files and directories through the claimed stage directory. Admission checks
each name against the object created under its original parent, as well as
checking contents and mode. Replacing a file with identical bytes or moving
the original children into a new directory fails admission.

A new checkout can contain at most 4,096 entries, counting both directories
and files. The transaction retains one handle per entry, in addition to the
stage, proofs and bounded traversal state. A lower OS handle limit can stop
a fetch earlier. Linux pins the inode and Windows holds the file open while
checking the volume and file ID. This evidence lives only in the transaction
and never changes the portable inventory. The writer owns the private stage
exclusively, including the Linux directory creation and reopen interval.
Writers serialize publication under the slot lock. They release child handles
after the last identity check and before rename on both platforms. A failed
check or release stops publication and the transaction attempts cleanup.
Public diagnostics omit the private stage path. Manifest errors retain the
fetched source for positions. Synthetic cache errors have no source offsets
and never read a file named by a display label.

After publication, additional
files under a committed package root's `target/` directory (at the checkout
root or a subdirectory containing a tracked `typelisp.pkg`) are allowed as
derived outputs.
Tracked files there can serve as the manifest entry or as imported sources. The compiler
checks the path and blob of every source or include it loads from the fetched
checkout, including transitive imports. Only exact tracked file names qualify.
A `target/` directory elsewhere receives no exclusion. Version 1 and older alias-keyed checkouts are ignored. A corrupt entry is quarantined after a complete replacement is
fetched and verified. If the remote is unavailable, verification failure stops
the build and reports the corruption.

On Windows the checkout, the cache, its proof files and the dependency build
outputs use extended-length paths, so they are not limited to `MAX_PATH`.

### Inspecting the package cache

`typelisp cache location` prints the effective versioned cache directory and the
selected manifest. Run it from the package directory or a subdirectory, or
supply `--manifest-path <path>`. The command uses the same project namespace
as builds when `cache-dir` is configured. The cache directory can be absent.

`typelisp cache status` also inspects the selected package's `typelisp.lock`
and lists all of its declared remote references in alias order, including
inactive references. It can run without a lockfile, a `target` directory, or
a buildable target. It lists published revision slots unreferenced by that lock
in cache path order. Staging and quarantine directories are excluded.

- `missing` means the locked slot could not be found. `partial` means an entry
  exists but lacks metadata or its completion marker.
- `inactive` means the locked slot is absent and the reference's targets
  exclude this host in every context; it is never fetched here and does not
  fail verify.
- `corrupt` means the metadata, marker, cached manifest, or entry type failed
  a check. `metadata-complete` means the v2 metadata identifies the locked
  slot and contains a well-formed inventory digest, the v2 completion marker
  matches, and a regular cached manifest was observed.
- `unreferenced` identifies an orphan directory. `unavailable` indicates a
  failed observation, such as an inaccessible directory or a disappearing
  entry during the scan.

Sizes count regular-file bytes, including metadata, repository internals and
derived outputs. Link and special nodes contribute no bytes. Status reports
unverified integrity for every entry.

`typelisp cache verify` checks each lock reference against its locked Git
commit and checkout inventory using the same source validator as a build.
It reads and hashes tracked files and rejects extra inputs. Root cache proof
files and `.git` are outside the source inventory. Generated files under the
root `target/` directory are allowed, and tracked files there still have to
match the commit. Orphan entries are listed with unverified integrity. Verify
reports unavailable if the published directory changes during the check.
Size is best effort and can be unavailable for a verified checkout.

Location, status and verify run without invoking Git, accessing the network,
acquiring a writer lock, creating directories, repairing entries, or changing
files.
They accept `--message-format <human|json>`. JSON uses the schema-1
[CLI event stream](cli-events.md). Unavailable observations, inventory or lock
errors, missing or non-regular selected manifests, and invalid arguments yield
a nonzero exit. Status can report ordinary missing, partial and corrupt cache
states successfully. Verify reports all selected failures before exiting
nonzero, and succeeds with no locked references when the inventory is readable.
Run `typelisp cache --help` for the supported commands and options. The CLI
rejects unknown commands or options, positional arguments, missing or duplicate
option values, and unsupported message formats.

### Pruning the package cache

`typelisp cache prune` lists cache slots that no row of the selected
package's `typelisp.lock` references. Every declared row protects its slot,
including rows for other targets, tests or inactive dependencies. Without
`--apply` the command only reads, and repeated runs print the same sorted
`candidate` rows. Nothing is pruned implicitly: builds, fetches and queries
never prune.

`typelisp cache prune --apply` holds the package-lock writer lock, rereads the
lock, and takes the cache namespace lock `prune.lock` in the cache directory.
It then recomputes the candidates, so an earlier dry run authorizes nothing.
Each candidate is checked again under its slot lock. An entry that a lock row
now references is reported as `skipped ... referenced`, and one that changed
is reported as `skipped ... changed`. A pruned entry is renamed in place to
`<slot>.pruned.<token>` and reported as `pruned <slot> <token>`.

Builds pin each cache entry they use through `<slot>.lease` next to the slot.
The pin is taken before the entry is looked up or published and lasts until
the build process exits, so it covers compiler, TLCI and native-input reads.
Dependency workers pin the entries they receive. On Linux, child processes
inherit the pin and keep it after their parent exits. Prune never waits for a
pin: a pinned entry is reported as `skipped ... in-use`. A build that starts
while prune moves its entry waits for the move and then fetches the entry
again. Lease and slot lock files are coordination files and are never
deleted, including by purge.

`typelisp cache restore <token>` verifies the quarantined entry against its
own metadata and slot, then renames it back. It refuses to replace an
occupied slot. `typelisp cache purge <token>` deletes only the recorded
quarantined tree, without following links. Each prune writes a journal record
under `prune/<token>/` in the cache directory before it moves anything. The
record names the slot and token, never a remote URL. If a prune, restore or
purge is interrupted, the next command that takes the namespace lock completes
or rolls back the recorded step. Records are the only proof of ownership: age
and modification times are never used. None of these commands contacts a
remote.

To enable Bash completion for these commands, run
`source scripts/typelisp-cache-completion.sh` from the repository checkout.

Both executables and `staticlib` packages may declare normal TypeLisp package
dependencies, forming an acyclic DAG of `staticlib` dependencies. Each package
may directly import only the dependency aliases declared in its own manifest;
transitive `.tli` interfaces are loaded so public API types remain usable and
identical across diamond paths, while direct imports of undeclared transitive
dependencies are rejected. A dependency package's own `test-only` dependencies
and private `typelisp.lock` are ignored when it is acquired: the root package's
`typelisp.lock` owns pinned commits for the entire transitive graph. Every
package name in the graph must resolve to a single source path/commit, and path
dependencies inside a fetched package remain confined to that fetched checkout
root and subject to fetched link rules at every depth. The compiler-owned
standard library is not a package dependency.

### Test-only and target-specific dependencies

A dependency source may carry a `(context test)` qualifier, a
`(targets ...)` qualifier naming `linux-x86_64` or `windows-x86_64`, or both:

```lisp
(dependencies
  (core "../core")
  (test-kit (github "owner/test-kit" (rev "0123...")) (context test))
  (linux-io "../linux-io" (targets linux-x86_64))
  (windows-test "../windows-test" (context test) (targets windows-x86_64)))
```

Leave both out for a normal dependency on every target; spelling
`(context normal)` or naming both targets is rejected. The target is the
TypeLisp target selected by `--target` or the manifest, not the host. The
`dev` profile and `cfg test` never activate a dependency.

Every command first selects the dependencies active for its target and phase.
An inactive dependency is never resolved, fetched, built, or linked, so its
path may be absent:

| Phase | Active dependencies |
| --- | --- |
| `build`/`run` emission, archives, public `tli`/`tlci`, link, freshness; plain `doc` | normal |
| `test`, `test --check`, `doc --test`, inline tests and doctests in `build`, `check` and `lint`, `lint` dead-code analysis and sources only `cfg test` code reaches, editor checks of files other than the entry | normal and test-only |
| entry checking in `check` and `test`; `lint` of sources the entry reaches without `cfg test`; editor checks of the entry | normal |

Import a test-only dependency from test material under `cfg test`, for example
`(cfg test (import test-kit.src.lib as kit))`. A production entry that imports
it fails to resolve the alias. A `staticlib` may declare test-only
dependencies for its own `test`, `check`, and `build` validation. When an
application acquires that library, its test-only declarations are ignored and
its inline tests are validated only when the library is itself the root.

`typelisp.lock` (version 2) records every declared remote dependency with its
`context` and `targets`, so one lock serves every command and target. For a
`rev` pin, both the lock pin and the recorded commit must match the manifest
revision before cache lookup. A matching tag or branch pin can replay its
recorded commit even after the ref moves. An inactive dependency is never
fetched or checked out. It uses the manifest revision, a matching named pin's
recorded commit, or native smart HTTPS ref discovery
for a missing or refreshed branch or tag. The client uses platform trust
and the server's hostname, with a separate 60-second deadline per inactive
pin. It follows no redirects and sends no credentials. Active checkouts use the same
transport and mirror.

The configured mirror is trusted to name the object ID. Lock rows always
use the original GitHub URL. The client matches the full ref name byte for
byte, including UTF-8, and records the peeled ID of an annotated tag.
A listing alone cannot verify the object's type or contents. The client
requests no pack and verifies the checkout if the dependency becomes
active. It accepts at most 65,536 refs and 32 MiB per response, and rejects
ambiguous, symbolic, unborn or malformed pins. A failed lookup leaves the
lock untouched and stops before any active checkout can populate the cache.

`--locked` requires an exact entry for every declared remote
dependency before any cache or Git work. Run `--update-lock` once to replace
a version 1 lockfile.

Every package command (`build`, `run`, `check`, `test`, `doc`, `lint`,
`config show`, and `fetch`) takes one package policy and hands it unchanged to
its workers:

| Flag | Lock | Network | Package cache |
| --- | --- | --- | --- |
| (none) | read and maintained | online | fetched and repaired as needed |
| `--locked` | complete, never rewritten | online; may fetch a locked commit | fetched and repaired as needed |
| `--offline` | maintained only when every row is provable locally | no remote ref discovery or fetch | verified existing entries only |
| `--frozen` | as `--locked` | as `--offline` | nothing created, repaired, or moved |
| `--update-lock` | regenerated | online | fetched as needed |

`--offline` accepts a `rev` pin, or a tag or branch with a matching lock entry,
and combines with `--update-lock` only when every pin is a `rev`. A missing or
corrupt cache entry fails offline, naming the alias, commit, and cache path,
without the remote URL. Contradictory or repeated flags fail before any I/O.

`typelisp fetch [--manifest-path <file>] [--target <target>]
[--dependency-context normal|test] [--message-format human|json]` resolves the active remote dependencies
(default context `test`), publishes their verified sources, and maintains the
lock, without compiling anything. After it, `--frozen` and `--offline`
commands for that target need no network:

```sh
typelisp fetch --locked
typelisp test --frozen
```

Use `typelisp fetch --locked --message-format json` to follow a cache fill.
The [CLI event stream](cli-events.md) reports cache hits and misses separately
from native acquisition, checkout verification, publication or reuse, and
cleanup. The lock and command have their own outcomes. An admitted exact
cache hit needs no acquisition.

`typelisp tree [--manifest-path <file>] [--target <target>]
[--dependency-context normal|test] [--invert <selector>|--duplicates]` lists
the root package's direct dependencies in manifest order (default context
`test`). The root owns every normal dependency, so the graph is one level deep.
Each line names the alias, the package (`?` until its manifest is read), the
declared source, the locked commit, and a status:

```text
app 1 (target linux-x86_64, dependency context normal)
  util -> util 0.2.0 (path "../util")  active
  zcore -> pin_dep 1 (git "https://github.com/a/core.git" rev "0123...") locked 0123...  active
  later -> ? (git "https://github.com/a/core.git" tag "v1")  unresolved: no typelisp.lock row
  kit -> ? (path "../kit")  omitted: test-only, inactive in dependency context normal
```

`active` dependencies have a readable manifest. `omitted` dependencies are
inactive for the selected target or context, and their checkout is never
opened. `unresolved` dependencies are active but have no `typelisp.pkg`, no
`typelisp.lock` (or no matching row), or no package cache entry for the locked
commit. `tree` reads only the manifest, the lock, and the package cache: it
never fetches, writes the lock, builds, or runs anything, so run `fetch` to
resolve an unresolved remote. An invalid lock or root manifest fails with no
output; an invalid dependency manifest prints its diagnostic, marks the line
`unresolved: invalid typelisp.pkg`, and exits 1.

`--duplicates` keeps the lines that share one source with another alias, that
provide a package name another source also provides, or that pin the same
remote differently, each naming the first such alias in manifest order.
`--invert <selector>` prints one source and the root's edges to it. The
selector is an alias first, then a package name; a package name that several
sources provide is ambiguous and the error lists their aliases. An unknown
selector lists the declared aliases.

`typelisp metadata [--manifest-path <file>] [--target <target>]
[--profile <name>|--release] [--cfg <name>]...` prints one JSON document on
stdout for tools, and nothing else; diagnostics go to stderr. It runs `tree`'s
dependency query in the `test` context, so it reads the same manifest, lock and
package cache and never fetches, writes, builds or links. Paths are absolute;
equivalent invocations, from any subdirectory, print the same bytes. Remote
credentials and private cache components are redacted as in the event stream.
`schema_version` is `1` and, like the other JSON documents, follows the
compiler until language 1.0: a field change bumps it, and no older shape is
kept. Top-level fields:

- `target`: the effective target. `root`: the root package's id, `"root"`.
- `config`: the effective `target`, `profile`, `opt-level`, `backend-mode`,
  `debug`, `cfg` and `stdlib-root`, each `{key, value, origin, reason}` exactly
  as `config show --format json` reports it.
- `packages`: the root, then each source the edges reach in manifest order.
  `id` is `path:<directory>/` for a local source, `git:<remote>@<commit>` for
  a locked remote (or its `rev` pin, or `#<pin-kind>=<value>` while unlocked),
  and `invalid:<alias>` for a source that does not parse; aliases of one source
  share one package and distinct commits stay distinct. `remote` and `commit`
  are the declared remote and exact locked commit (`null` for a path).
  `availability` is `available`, `inactive` (only omitted edges reach it; it is
  never opened), or the edge's `unresolved: ...` reason. `manifest`, `name` and
  `version` are `null` unless the manifest was read. `targets` holds the one
  implicit target per package, `{id, kind, artifacts}`, whose `runtime`, `tli`
  and `tlci` are the paths a build of the selected profile and target would
  write; they need not exist. A dependency's `runtime` is under
  `target/<profile>/deps/`.
- `edges`: each declared dependency in manifest order: `id` (`root/<alias>`),
  `from`, `to` (a package id), `alias`, `declared` (the source as written),
  `test_only`, `normal` and `test` (`{active, reason}` for that context), and
  `status` as `tree` prints it.
- `native_link`: the production link plan in the build's order: the root
  manifest's `(link ...)` inputs, then each normal dependency's static archive
  and native inputs for the target. `entries` are `{kind, value, declared_by}`
  with the same values as the built binary's `.runtime-inputs`
  `native-link`/`native-link-value`/`native-link-declared-by` fields, and
  `linker_args` is the native linker's argument list in link order, including
  the Linux `--start-group`/`--end-group` boundary. Test-only dependencies never appear.
  `scope` is `"manifest"`: a source's `extern` link metadata needs a compile
  and is not included. `complete` is false when a normal dependency is
  unresolved, so the plan lacks its inputs.

A missing or invalid root manifest, lock or dependency manifest, or an invalid
link input, fails with its diagnostic and no document. A consumer checks the
version and the references:

```sh
typelisp metadata > meta.json
jq -e '.schema_version == 1
  and ([.packages[].id] as $ids | all(.edges[]; .to as $to | $ids | index($to)))' meta.json
jq -r '.native_link.entries[] | "\(.kind) \(.value)"' meta.json
```

A library that needs no host catalog omits the image. Removing the last
macro retires the previous catalog unless other compile-time metadata still
requires it. A macro-defining package includes one deterministic
registration-table record per package-owned macro. Supported
expression/value transformer bodies compile into native template (nested calls,
literals, plain symbols, unquoted operands, and unquote-splicing), literal,
computed-if, and fold entries; supported let-rooted bodies evaluate computed
binding inits through host session locals and emit compiled template, bracket,
borrow, array, match, and let declarations the same way. Unsupported bodies
retain explicit registration shells for interpreted fallback. For example,
after building the manifest above in the default profile, inspect its
compile-time interface with:

```text
typelisp inspect target/dev/my-app.tlci
```

The command validates and renders the image header, sections, package metadata,
source binding, and frontend-surface inventory. It does not execute image code.

Package builds open the selected images while walking the dependency graph
and retain their admission state in a job-owned registry. The selected
interface and image must match the package name and version and the running
compiler's producer identity. The loader checks container integrity and the
exact package-owned source set before native use. A code-bearing image must
also match the compiler's build-host platform and callback ABI, and every
named host import must resolve before the loader maps it.

Ordinary source resolution still decides which macro declaration is visible,
including aliases and shadowing, before a catalog can affect execution. The
resolved declaration's physical defining source selects its owning dependency
catalog. Metadata-only images are portable trusted zero-entry catalogs: they
are admitted without executable mappings, fixups, imports, or registrations.
Code-bearing mappings are writable only while the loader applies fixups and
binds imports; rodata is then read-only and code is read/execute. The registry
owns the mapping and its indexed entries for the compiler job's lifetime.

A resolved native entry is a lifetime-bound capability containing its registry
handle, slot, package/image key, registry generation, and mapped-entry
generation. The compiler revalidates the complete capability immediately before
dispatch. `Expr` transformers consume the already checked direct operands;
`Module` and `Decls` transformers consume the exact bound environment. A
status-0 call that returns a result commits exactly one host-owned handle
through the ordinary transactional expansion path, while any nonzero status
discards the session without partially inserting generated syntax. A status-0
no-result call commits nothing and follows the shell policy below. Native
dispatch failures name the package and version, image path, and macro identity.

A first status-0 native no-result outcome marks that entry as a shell for its
current mapping generation and reuses the prepared operands for deterministic
source CTFE. Known shells, uncataloged identities, metadata-only catalogs, and
missing, stale, malformed, wrong-platform, unsupported, or otherwise
unavailable images never enter mapped code and follow the same source policy.
If package source no longer matches an image, admission records a stale,
zero-map replacement generation and invalidates capabilities from the old
mapping. Rebuilding the image admits a new generation and restores native
execution; an unchanged exact key is then reused within that generation.

The image content hash and exact-source binding are deterministic integrity and
rebuild identities. They establish that a local/source-built artifact matches
the resolved source, but they are not cryptographic signatures or proof of a
publisher's identity. A future distributed or prebuilt-package authenticity
scheme therefore remains a separate trust layer.

Runtime outputs and the host comptime image have independent freshness. A
second identical build reports each as `Fresh`, preserves the assembly,
object, runtime artifact, and `.tlci` bytes and modification times, and does
not rerun assembly, archiving, or linking. Every package-owned source
path and byte participates in the `.tlci` source binding, so any source
add/remove/edit updates that image even when its native runtime assembly is
unchanged. A comptime-only edit may therefore build only `.tlci`; a runtime
source edit normally builds both sides. Conversely, a runtime target, profile,
optimization/debug setting, link input, dependency archive, or native-tool
identity change builds the affected runtime side while preserving byte-identical
host `.tlci` output. Backend settings also affect `.tlci` when they change its
compile-time metadata or code.

A library (`lib`) publishes a canonical UTF-8 v2 record beside its archive,
for example `target/dev/libmath.a.generation` on Linux. A dependency build
uses `target/dev/deps/libmath.a.generation`. The Windows target uses
`math.lib.generation`. Records contain only deterministic one-component
relative names, exact byte lengths, full SHA-256 digests, portable file modes,
and normalized build/freshness metadata — zero absolute, conventional, stage,
scratch, or working-directory paths. Linux and Windows records under one
profile coexist and share one unchanged immutable host-TLCI generation. Each
record selects immutable verified support generations under the adjacent
`.generations/<64-hex>/` directory: metadata (the `.tli` interface and
length-framed transcript of request, resolved inputs, providers, outputs, and
lint results), an optional native runtime generation (assembly, archive, and
`<package>.h` + `<package>.c-abi-manifest` when the package declares
package-owned `(:c-export ...)` functions; omitted by interface-only checks),
and an optional host-TLCI companion generation. When a `staticlib` package has
zero package-owned `(:c-export ...)` declarations, `<package>.h` and
`<package>.c-abi-manifest` are omitted and any stale views are retired on
commit; `typelisp clean` removes them as well.

The compiler verifies the selected immutable generations against their recorded
byte lengths, modes, and SHA-256 digests before reusing any side. It also
checks the interface, host catalog, archive inventory, and (when present) the
C ABI manifest schema, build coordinates, semantic `abi-digest`, and
archive/header bindings directly from the verified generation bytes. A missing,
malformed, legacy v1, damaged, or inconsistent record or generation triggers a
full verified rebuild. A matching request still requires a load to check which
imports actually resolved. Required lint work can report `Built` even when the
per-artifact events show a retained archive.

The compiler commits each support generation without replacing an equal
existing generation, then atomically replaces the v2 record after verifying
every binding. It then streams non-authoritative conventional views (atomic
copies, never hard links) only for changed sides, including `.runtime-inputs`
and `.lint`. A post-commit view failure is reported separately without rolling
back the committed record. Package freshness, dependency TLCI/SPMD admission,
`test`, and links use strictly the verified generation bytes — pathname-only
external linkers materialize verified archive bytes into private consumer
snapshots (`.generations/.tl-snap-*`) that auto-clean on exit and never leak
into records, freshness keys, or diagnostics. Deleting or poisoning
conventional views never affects freshness, execution, or dependency builds; if
an external tool needs conventional views recreated, run `typelisp clean` and
rebuild. Metadata and build events retain the conventional paths.

An executable (`bin`) package publishes its runtime outputs through one
canonical UTF-8 v2 generation record, `<runtime-artifact>.generation`. The
record names one immutable runtime generation directory below
`target/<profile>/.generations/<64-hex>/`, holding the assembly, object,
executable, optional debug symbols, and `.runtime-inputs` sidecar, each bound
by exact byte length, full SHA-256, and portable file mode, plus the SHA-256 of
the versioned `typelisp-package-runtime-inputs-v5` canonical freshness identity.
That canonical identity hashes the validated canonical native-link manifest,
selected profile/tool identities, and typed role/name/length/full-SHA-256
admitted content children (with zero host paths, working directory, raw
argv/env, inherited search variables, or sampled tool digests), while the
`.runtime-inputs` sidecar appends the declared `native-link*` origins for
inspection and `typelisp metadata` parity. The v2 record is replaced atomically
only after its generation is complete and verified; a failure before record
cutover leaves the previous record authoritative and never rollback-deletes
globally published support generations. Conventional files beside the record
are non-authoritative post-commit atomic copies (never hard links): freshness
and `typelisp run` verify strictly from the v2 record and immutable
`.generations/<64-hex>/` bytes (with `run` launching an exclusively owned
private `.generations/.tl-snap-*` consumer snapshot), so deleting or poisoning
conventional copies never invalidates freshness or execution. Any missing,
malformed, legacy v1, wrong-kind, or damaged record or generation rebuilds. On
Windows a copy that is a running executable is renamed aside before its
replacement is installed; a post-commit view failure is reported separately
without rolling back the committed record. Writers hold the profile lock,
sweep abandoned writer stages (never active `.tl-snap-*` consumer snapshots),
and collect generations unreachable from readable records.

Self-host bootstrap builds the compiler's exact embedded stdlib source set into
a source-bound `stdlib.tlci`, embeds it in the next compiler stage, and validates
all registered macro identities through the production loader. A bootstrapped
compiler exposes that payload as `typelisp inspect embedded:stdlib.tlci`.
Published compilers use that trusted catalog, and trusted dependency catalogs,
by default on Linux and Windows.
Macro expansion maps the image once per expansion pass and checks each stdlib
macro whose source has exact embedded provenance against the native catalog. A
byte-identical checked-in source root may retain that provenance; any modified,
unavailable, or otherwise untrusted source stays on deterministic CTFE.

A cataloged macro with a compiled entry dispatches natively and commits the
transformer's result directly. Uncataloged identities and registration shells
fall back to CTFE. Compile-profile counters report catalog hits, misses, load
failures, native dispatches, native result kinds, and interpreted fallbacks
separately. The two-host profile differential compiles the same corpus through
trusted native and forced-source routes and requires byte-identical assembly
and equivalent diagnostics; the sustained batch gate also crosses repeated
pool reset and image release/remap cycles.
`typelisp run [--manifest-path <typelisp.pkg>]` uses the same package
resolution and build profile rules, then executes `bin` package artifacts;
runtime arguments are passed after `--`.

TypeLisp writes GNU `.a` archives on Linux and Microsoft COFF `.lib`
archives on Windows. The in-process assemblers provide the object bytes and
their defined external symbols. The archive writer preserves module order and
uses logical member names derived from package and module identities. The GNU
index follows member order and each member's export order. The Microsoft
library adds a second index sorted by symbol bytes, with ties in first-index
order. Ordinary members use zero timestamps, user IDs and group IDs and
fixed member modes. The Microsoft long-name member uses blank metadata.

The package freshness record includes the target, archive profile version,
in-process assembler route, and a digest of the published archive bytes. The
digest covers logical member identities, object bytes, and export indexes.
The producer identity, manifest and source inputs govern when those bytes
are regenerated. A failed render or staged write preserves the previous
generation. Builds for the same package profile share a persistent lock
beside the output directory, such as `target/dev.typelisp-artifact.lock`.
Linux, COFF, and interface-only builds hold it from freshness checking
through publication and stage cleanup. `typelisp clean` takes the same lock
while removing the profile outputs. Contenders wait with normal cancellation
delivery. The host releases the advisory lock when its owner exits, and the
lock file stays in place for subsequent operations.

During library publication Linux defers SIGINT and SIGTERM with default
dispositions when the CLI thread did not already block them. Windows defers
Ctrl+C and Ctrl+Break on attached consoles. Cancellation stays deferred
through stage cleanup. Handled Windows console cancellation exits with
status 130. Cancellation observed at the final check before replacing the
record leaves the preceding selection in charge. A later interruption or
copy failure can leave the new selection installed with incomplete copies.
Dependency workers use the same publication path. Stopping only the scheduler
does not signal its workers.

Forced termination can leave incomplete stages or unselected generations.
A subsequent writer removes abandoned stages and collects generations
unreachable from readable records. `typelisp clean` enumerates all profile
directories under `target/` (not only `dev` and `release`, skipping reserved
`target/typelisp` and `target/doc`), takes each profile's lock, removes only
exact package-owned `.generation` records, conventional views across Linux and
Windows (`bin` and `staticlib`, root and `deps`), and non-active private
stages, and reclaims `.generations/<64-hex>` only when proved unreachable from
every surviving `.generation` record in that profile directory. It fails closed
if any surviving record is malformed or unreadable, preserves sibling packages'
records, views, and shared generations, never reclaims active writer or
`.tl-snap-*` consumer snapshots, and never follows symlinks or reparse points.

Owned archives require no external archiver. The archive producer uses the
in-process assemblers on both hosts. `config show` reports the package
archiver row as the target's `builtin` in-process archive producer.
`TYPELISP_WINDOWS_LIB` is ignored: changing it or supplying an unknown
command leaves owned archive production and freshness unchanged.

Explicit native archives, including C-wrapper libraries, pass through to the
final linker in manifest order. A Windows executable with a declared native
library, search path, or linker argument uses the configured external linker.
With JSON build output, the `link-plan` event names the external-selection
reason and the `native-tool` event records the linker and its status.

The package path in [#7395](https://github.com/JoNil-Botta/typelisp/issues/7395)
was proposed for the interim IR-to-object backend, retired in
[#10193](https://github.com/JoNil-Botta/typelisp/pull/10193).

The in-process assemblers provide ordered export summaries to the archive
writer. This handoff superseded the direct `CompilerObjectImage` adapter
proposed in [#7480](https://github.com/JoNil-Botta/typelisp/issues/7480).
On a fresh build the compiler checks the recorded member names and their
order against the published archive. A missing or mismatched inventory
triggers a rebuild.

The stdlib sysroot builder checks the staged interface and archive before
publishing the target directory. Publishers serialize per output target.
New directories install in one rename, and hosts with directory exchange
can replace an existing pair in one operation. The portable replacement
path restores both previous files if publication fails.

Dependencies may be local paths or git/GitHub pins (`rev`, `tag`, or
`branch`). Remote pins resolve through `typelisp.lock` — a deterministic
S-expression lockfile recording alias, normalized URL, pin, activation, and exact commit —
and a content-keyed package cache under `target/typelisp/cache/`. `--locked`
requires matching lock entries and never rewrites the lockfile; `--update-lock`
intentionally refreshes remote pins and commits only changed canonical bytes.
The root package owns every lock entry for the full transitive graph (using
`<package>/<alias>` for transitive remote dependencies); a fetched or local
library's own `typelisp.lock` is never consulted.

Fetched packages are confined to their locked cache checkout. TypeLisp carries
the remote provenance after resolution rewrites a dependency to a local cache
path, checks the manifest and entry without following links, and rejects any
package-controlled symbolic link, Windows junction/reparse point, or other
special node before compilation or root-package consumption. The diagnostic
names the package, field, requested path, and allowed checkout root. This
physical boundary applies only to fetched packages; local root and path
dependencies keep their existing relative, absolute, and symlink behavior.

Package edits publish one generation of `typelisp.pkg` and the optional
`typelisp.lock`. The package reader recovers outstanding edits under the
crash-released `target/typelisp/locks/package-lock.writer-lock` guard. A
reader in a pristine package can capture its inputs without creating build
artifacts if the guard and private ownership marker are still absent after the last file read. Dependency resolution binds the exact manifest and lock bytes
before fetching. The dependency worker receives those bytes over stdin.
Compilation and network access take place after guard release.

A writer reacquires the guard, recovers an interrupted transaction, and
compares both current files with its proposal and original snapshot. An
identical winner is reused. After a conflict, rerun the command against the current files. Byte-identical documents keep their
modification times. A lock-only update flushes, rereads and reparses the stage
before its single atomic replacement.

For a manifest edit, a claim beside the guard reserves a private
`.typelisp-package-edit` directory on the package filesystem. A pre-existing
unclaimed directory blocks publication. An ownership marker inside the reserved area lets readers recover even after derived files under `target/` have been cleared. The writer stages the old and new
images, including lock absence, then publishes their versioned SHA-256 journal
by atomic rename. A reader after process termination discards a partial
preparation before journal publication or completes the published edit. It
checks both destinations against the recorded generations before replay.
Unrelated destination bytes or damaged journal data produce a diagnostic and
preserve the evidence. Restore the expected bytes before retrying recovery.
Only the four fixed image names, ownership marker, replacement stage and journal belong to the
transaction. Journal data never supplies a pathname.

These guarantees cover cooperating processes and process termination on Linux
and Windows. Editors outside the protocol can observe the individual renames.
An external edit that races the final comparison and OS replacement requires
coordination by the editor. The filesystem flushes staged files. Directory entries have no
sudden-power-loss durability guarantee.

Every dependency package must be a static library, and dependencies form an
acyclic DAG built in topological post-order. Each package may import only the
aliases declared in its own manifest; transitive interfaces load for public
types and share one identity across diamond paths. Each package name in the
graph must resolve to one source, and anything brought in by a fetched package
remains confined to its checkout root and obeys fetched link rules at every
depth. Ready libraries may build concurrently where the host supports it, and
the root links deduplicated transitive archives and native link rows. Inside a
package build, an import whose leading segment is a dependency alias, such as
`(import math.src.lib)`, resolves from that dependency root.

The optional `(link ...)` section declares native link inputs per target and is
not a TypeLisp package edge, so it is valid in a `staticlib` manifest. A
wrapper library's section states what its consumers need: an executable that
depends on it links with the wrapper's all-target inputs and its inputs for the
executable's target, so the executable's manifest does not repeat them. The
wrapper's relative search paths resolve against its own manifest. A fetched
wrapper's declared search paths must name committed directories outside the
root `target/` and cache bookkeeping. In all three fetched library lists, use
plain names such as `raylib`, `stdc++` or `kernel32`. Libraries and search
paths requested by several packages link once, raw arguments stay with each
package, and on Linux the dependency section is one linker group, so vendored
archives may reference each other. A missing native library is reported with
the manifest field that requested it, and the runtime-inputs sidecar records
who declared each link input. On Windows targets, `(link ...)` also accepts
`(windows-resources "app.res" ...)` and `(windows-manifest none | default |
(file "app.manifest") | (structured (execution-level
as-invoker|highest-available|require-administrator) (active-code-page utf-8)))`
directly or inside a nested `(windows ...)` scope (rejected inside `(linux ...)`,
with duplicates across scopes rejected). Declared `.res` files merge across
packages with provenance; the root package owns the application manifest, and
dependencies with a non-default `windows-manifest` are rejected. Every `.res`
file, manifest policy, and `(file ...)` manifest is validated (including
duplicate resource leaves and `RT_MANIFEST` conflicts) before PE serialization
and before any host linker runs, with no `mt.exe`, `rc.exe`, or `cvtres`
invocation, and is hashed into the `.runtime-inputs` v5 canonical freshness
identity. On Linux any non-empty active link input classifies the package from
the freestanding static link to the internal dynamic ELF link under an
explicitly selected sealed `dyn-nonpie` toolchain profile (`--toolchain-profile
<id>` or `typelisp toolchain select`); ordinary builds never probe ambient
`TYPELISP_LINUX_CC`, `CC`, `PATH`, or `LIBRARY_PATH`. Libraries are resolved on
declared search paths and the selected sealed profile's library roots, and a
GNU linker script resolves the files and `-l` libraries it names through the
same sealed search list. Every admitted link input contributes its typed role,
canonical name, exact byte length, and full SHA-256 digest to the v5 freshness
identity.

Test/dev-only and target-specific dependency contexts are future syntax. If
added, library test dependencies must remain isolated from normal archives,
TLCI images, locks, and consumer graphs, and dependency eligibility must be
checked for each consuming target. Future `tree` and metadata commands must
show only direct normal root edges and reject deeper edges as invalid input.
Registry support, semantic-version solving, and workspaces are deferred by
design: the model is deterministic zero-dependency builds through native Git
smart HTTPS plus checked-in root-lock replay. See [SPEC.md §4.6](../SPEC.md) for
the full contract.

Package source discovery walks `.tl` files below the manifest directory,
skipping build/VCS state, nested package roots, and `tests` directories
(reserved for `typelisp test` integration discovery and fixture corpora). Names
spelled exactly like a lock stage sibling (`typelisp.lock.stage.<pid>.<n>.<n>`)
are never package content at any depth, and an entry removed between the
directory listing and its inspection is skipped rather than failing the scan;
every other inspection failure still fails it.
Package `check`/`build` validate the entry's reachable import closure;
package `lint` checks every discovered source.
Package `test` validates the same production entry closure before checking or
running its inline/integration harnesses, including zero-test runs and selectors
that match no tests. `test --list` skips this production preflight. Disconnected
production modules without inline tests remain outside that closure.

### Environment inputs

An invocation captures its working directory and stdlib fallback when it
reads its compiler options. Manifest paths resolve from the declaring
manifest directory. CLI paths and a relative stdlib fallback resolve from
the captured working directory.

Package builds select their external tools before dispatching dependency
work. Linux assembly runs inside the compiler. Serial builds and dependency workers use those same bindings
for artifact fingerprinting and execution. Workers receive the effective
package metadata and the digest of the manifest source the parent parsed.

In the resolver API, `ResolvedCompilerConfig.values.stdlib-roots` holds the
ordered logical roots and `stdlib-bindings` holds their paths on the current
host. Both vectors use the order of `origins.stdlib-roots`. A package resolves
logical names relative to its manifest. Source commands use the invocation
directory. When a root is on another drive, its logical name starts with
`./volume-N/` and contains the path within that drive. The first external
volume is numbered zero in search order. Drive letters stay in the bindings.
Loaders and configuration renderers that display a local file path
should use the binding at the same index.

`CliCompileOptions.paths` owns the TLI sysroot and extra TLI paths.
`compiler-invocation-origin` identifies the selection for a host setting,
and `native_tool_config_core.SourceToolBindings.origins` identifies the native
tool selections. `paths.native-tools` binds the Git executable and both target
toolchains before compilation. Worker transport also preserves the per-tool
environment supplied by MSVC discovery. The artifact fingerprint stores SHA-256
digests of the selected native environment inputs and tool overrides. The
subprocess inherits other environment variables normally. A captured empty value
stays empty. A selected variable absent at dispatch is removed from the
subprocess environment even if an intervening launcher supplied it.
`paths.executable` selects the worker launcher. `paths.sysroot.image-path`
locates the compiler image. Workers and source fallbacks share the package
metadata acquired for a command. A doctest or dependency-build worker receives
the bytes of admitted dependency manifests on stdin. Fetched-library doctest
discovery and extraction scan source bytes checked against the checkout
inventory. Native and doctest workers receive the resolved scalar and list
origins with the logical roots.
`build-package-emit` takes the complete `ResolvedCompilerConfig`.
`resolved-compiler-origin-reason` borrows an origin for display.
The resolver records debug mode per invocation. The compiler job carries it
into lowering, optimizer span handling, backend emission, and native linking.
Pass dumps, tracing, and IR verification use the active compilation's
diagnostic settings and restore the enclosing settings when the job ends.

| Environment input | Use |
| --- | --- |
| `TYPELISP_STDLIB_ROOT` | Last configured stdlib search root, after invocation and manifest roots and before the embedded stdlib. |
| `TYPELISP_SYSROOT` | Automatic prebuilt stdlib location. A missing foreign target uses source. `none` disables discovery unless the invocation explicitly selects a sysroot. |
| `TYPELISP_REMAP_PATH_PREFIX` | A `FROM=TO` mapping for emitted debug paths when debug information is enabled. |
| `TYPELISP_LAZY_IMPORTS`, `TYPELISP_LAZY_DOTTED_IMPORTS` | Loader execution policy. `0`, `false`, or `off` disables lazy imports. |
| `TYPELISP_BACKEND_CODE_MODEL` | Code model for emitted native artifacts. |
| `TYPELISP_LINUX_CC`, `CC`, `TYPELISP_WINDOWS_LINK` | Host tool bindings. Native tools also inherit OS search paths and toolchain environment. A selected toolchain profile ignores all of these. |
| `PATH`, `LIB`, `LIBPATH`, `LIBRARY_PATH`, `LD_LIBRARY_PATH`, `COMPILER_PATH`, `GCC_EXEC_PREFIX`, `SDKROOT` | Native tool search and execution inputs recorded in package artifact fingerprints. |
| `TYPELISP_DOC_OPEN_PROGRAM`, `DISPLAY`, `WAYLAND_DISPLAY`, `SESSIONNAME`, `WT_SESSION` | Documentation viewer and graphical session detection. |
| `XDG_CONFIG_HOME`, `HOME`, `APPDATA` | Machine-local preference file discovery on the host. |
| `TMPDIR`, `TEMP`, `TMP` | Machine-local temporary directories. |
| `TYPELISP_DEPENDENCY_TLCI_VERIFY`, `TYPELISP_DEPENDENCY_TLCI_FORCE_SOURCE` | Dependency verification controls in builds that enable that instrumentation. |

Environment inputs cannot replace the selected target, profile, backend,
optimization level, debug mode, cfgs, or declared roots. A stdlib fallback is
searched when earlier providers do not supply the module. The `--locked`
policy requires the dependency pins already recorded in `typelisp.lock`.
