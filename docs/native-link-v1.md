# Native-link v1 semantic contract

`native_link_manifest` is the pure admission API for #7037. Its owned records
are read through immutable borrows. Builders transfer ownership; validation is
repeated when a caller presents a changed record. No cached acceptance flag can
make a subsequent mutation trusted.

The closed Linux executable route builds and admits this manifest before
reading the generated object or hydrated stdlib archive. The PE resolver uses
the Windows profile's named provider map. #7421–#7424, #7368, #7099/#7103 and
#7266 track the broader producers, adapters, consumers and cache projection.
The contract has no dependency on `build_run_core.SourceToolLinkInputs`.

## Save and inspect imported profiles

Run `typelisp toolchain --help` for the full option list. Each import reports
the supported modes and explains omissions. Add `--store` to persist each
supported profile. Without it, the command leaves the profile store alone.

On Linux, point discovery at a trusted GCC or Clang driver, give it an
existing absolute scratch directory and declare the libc runtime floor you
intend to support. The driver runs bounded probes in a clean environment.
Discovery does not run the link commands printed by the driver.

```sh
mkdir -p "$PWD/probes"
typelisp toolchain discover-linux --driver /usr/bin/gcc --dialect gcc \
  --scratch "$PWD/probes" --runtime-floor 2.17 --profile-id workstation --store
typelisp toolchain show
```

The optional Linux `--out-dir` writes standalone canonical frames into an
existing directory. They contain no root bindings. A frame by itself cannot
be copied into the store.

For x64 Windows, specify the VC, UCRT and UM library directories, linker,
archiver and exact versions to import without executing tools. For example,
given absolute paths in PowerShell variables for a matching installation,

```powershell
typelisp toolchain import-windows --vc-lib $vc --ucrt-lib $ucrt --um-lib $um `
  --linker $link --archiver $lib --toolset-version 14.44.35207 `
  --sdk-version 10.0.26100.0 --crt-modes md,mt --profile-id desktop --store
typelisp toolchain show --machine
```

Alternatively, `typelisp toolchain discover-windows --vs-root $vs --sdk-root
$sdk --profile-id desktop --store` derives the files from one installation.
Select exact versions when ambiguous. Only opt in to `--vswhere` or
`--probe-crt` with trusted executables and a scratch directory. The four CRT
choices are `md`, `mdd`, `mt` and `mtd`. Restrict them to the libraries present.
Storage seals the selected tools in each Windows frame, so its digest can
differ from an ordinary import that reports tool identities separately. A
symlinked tool is rejected for storage. Supply a regular file with the
expected tool name. Paths split and join at the separators the host honours.
On Linux a backslash is part of a file name, so a library directory ending
in one is read as written, and a tool whose name contains one is rejected.

### Records and diagnostics

The store is the `toolchain-profiles` directory beside the
[machine-local preferences](packages.md#machine-local-preferences). Each
import is an immutable generation, `generations/<G>`, of two versioned
records: `profile` holds the canonical frame and `bindings` the absolute
root bindings with the profile record's SHA-256. `<G>` is the SHA-256 of
the bindings record, so it fixes both. A head file per profile ID and mode,
named by the SHA-256 of the ID, names its current generation. Keep the store
private to the machine. Reimport after a move or update: identical profile
bytes under moved roots become a new generation.

Writers hold the stable advisory lock `store.lock` for the whole commit.
They write a generation in a unique create-only stage directory, flushing,
closing and rereading each file, then rename it into place. The head or
selection follows as a create-only stage that is atomically renamed over the
old file. An import that would replace an entry changed after the import
started reports a conflict and changes nothing. An identical import writes
nothing, so its files keep their timestamps. A failed commit removes exactly
what it created. Each mode commits independently, so a failed import can
leave earlier modes saved. Readers take no lock and always get one complete
generation, old or new, or a refusal.

Every writer recovers under the lock: it removes every stage name a killed
writer left, then, after its commit, every generation that no valid head or
selection names. A head or selection that cannot be read may name one, so
that pass removes nothing. Unknown versions and swapped, partial or damaged records
are refused by readers and never migrated, repaired or replaced by another
generation. A writer replaces them only by committing that same entry.
Recovery never runs a tool or discovery. Names outside this layout,
including the single-file records of earlier versions, are left alone.

`toolchain show` lists profile IDs and modes in byte order with schema,
target, runtime, SHA-256, files, tools, search directories and logical roots.
`--machine` returns JSON with `version` 1 and a `profiles` array. Both views
redact root paths by default. `--local` reveals the bindings. Each invalid
UTF-8 byte displays as U+FFFD. The record retains the original path bytes.
Import reports themselves include local paths.

A missing store lists as empty. A directory error fails the command.
An unreadable head or generation produces a diagnostic on stderr and exit status 1,
while valid records remain on stdout. Move stray backups out of the store
and reimport damaged or unsupported records. Readers and writers share
[record admission](../src/toolchain_profile_store.tl). They check the
canonical round trip, supported schema and extension, root coverage and
import identity. Every imported file, tool and interpreter must carry an
exact SHA-256 v1 content identity. Library search directories are separate
rows without one. Explicit imports require a linker and archiver, plus an
assembler on Linux. Each tool role can appear only once. Windows modes must
agree with the CRT startup, library schedule and entry point. Listing also
checks the filename. It neither executes discovery nor tests whether the
sealed files are still current.

### Select a profile for builds

Saving a profile does not select it for builds. Selection names one stored
profile ID, mode suffix included, per target:

```sh
typelisp toolchain discover-linux --driver /usr/bin/gcc --dialect gcc \
  --scratch "$PWD/probes" --runtime-floor 2.17 --profile-id workstation \
  --store --select dyn-nonpie
typelisp toolchain select workstation.dyn-nonpie    # or select an existing record
typelisp build app.tl --link-lib m                  # uses the selection
typelisp build app.tl --toolchain-profile other.dyn-nonpie
typelisp toolchain select --clear linux
```

`toolchain select <id>` (or `--select <mode>` after `--store`) checks every
file the current generation seals, then writes `selected-linux.selection` or
`selected-windows.selection` in the store under the same lock. The selection
pins that generation. A reimport committed meanwhile is a conflict. The
pinned generation stays stored until the target is selected again or
cleared. `build`, `run` and `test`
accept `--toolchain-profile <id>` for one invocation; it replaces the
recorded selection, and a build for the other target is refused. `config
show` reports the selected tools with origin `cli` for the flag and `user`
for the record.

A build resolves the selection once. It loads the pinned generation of a
recorded selection, or the current one for `--toolchain-profile`, and checks
the target. Before the first tool or file use, the resolving process
revalidates every sealed file, tool and search directory against its row. A
package worker receives the parent's profile ID, generation and store. A
worker that runs a tool loads and revalidates that generation again. One
that runs no tool keeps the selection unresolved and refuses any tool use.
The C-runtime link rereads the generation its process revalidated without
hashing its files again. At its spawn, a freestanding link checks the
linker's bytes against the profile's linker row. The tools then come from
the profile alone. The linker, archiver and driver are
the profile's tool rows, run with an exact empty environment. Windows links
pass `/LIBPATH:` for the bound library roots. The Linux C-runtime link uses
the profile's dyn-nonpie inventory. Under a selection, no `CC`,
`TYPELISP_LINUX_CC`, `TYPELISP_WINDOWS_LINK`, `TYPELISP_WINDOWS_LIB`, `PATH`
search, inherited `LIB`/`LIBRARY_PATH` or MSVC discovery runs, and the Linux
driver is never probed. Package freshness includes the profile ID and
generation.

Each of these fails the build before any tool runs, naming the selection and
its origin: an ID with no import mode or no record, a record for the other
target, a changed or missing sealed file, a moved or unbound root, and a
pinned generation that is gone or damaged. A reimport does not change what a
recorded selection builds with. A crash between the reimport and its
selection leaves the old selection, which still revalidates its own
generation. Rerun `toolchain select <id>` to use the new generation. After
moving or changing a toolchain, a stale digest asks you to reimport and
reselect: `--store --select <mode>`. A damaged selection file is
refused until it is selected again or cleared. Without a selection, builds
keep the ambient tool lookup and the Linux driver discovery cache, which
uses the same generation store under the user cache root and skips a save
when another build holds its lock. The ambient lookup reads `CC`,
`TYPELISP_*` and `PATH` from the environment captured at startup, but MSVC
discovery (`msvc.find-tool`) reads the live process environment when the
Windows tools are first needed. Removing ambient lookup from ordinary builds
is [#7424](https://github.com/JoNil/typelisp/issues/7424).

## Source extern diagnostics

The parser keeps the complete span of every `(:link-lib ...)`,
`(:link-search ...)` and `(:link-arg ...)` form on function and data externs.
For externs emitted by a declaration or module macro, the link forms share
the span of the outermost invocation in the declaring file. This also covers
templates defined in a different module and forms built with `expr-call`.
The list retains lexical order and duplicates through AST compaction, IR
copying and [interface projection](prebuilt-module-interfaces.md#per-module-record-tlimodulerecord).
Fetched-package validation reports the first offending form in declaration
order within each module, even when the interface projects functions before
data. Raw arguments still produce E0404 without quoting the argument. Invalid
library names and unconfined search paths still produce E0410.

The declaration supplies the path. The validator checks the range against
the tracked checkout bytes and reuses them for JSON byte offsets, with an
exclusive end just after the closing delimiter. No per-form path is decoded.
The build driver still groups and deduplicates inputs for execution. Ordered
manifest production remains part of [#7421](https://github.com/JoNil/typelisp/issues/7421).

## Semantic and operational ownership

`NativeLinkManifest` binds a target, ABI, output kind, logical artifact,
reproducibility policy and exact resolved-profile digest. Its single ordered
vector contains every input and control together with its provenance. Each event builder preallocates at most 65,536 slots and latches the first
capacity/type/budget error. Dependency section lowering preflights borrowed
requirements before cloning them; finishing preflights live data again. Ordinals
are dense from zero and event IDs are `e0`, `e1`, … . Equal payloads remain
separate events. Groups, whole-archive and preference scopes nest by kind and
ID; scopes cannot cross or reuse an active ID.

`NativePathRef` contains an ASCII logical root ID, nonempty relative bytes,
file kind and optional SHA-256 identity. Relative names use `/`, contain no
empty, `.` or `..` component, and contain no backslash, colon, NUL or control
byte. IDs use ASCII letters, digits, `.`, `_`, `:`, `-`. Symbols and declaration
names are nonempty control-free byte strings; they are not locale-folded or
assumed to be valid UTF-8. A package origin names a package-manifest file and an
object-directive origin names an object file. Source spans use checked u64
start/length arithmetic.

Host root bindings, output/tool paths and worker counts exist only in
`NativeLinkInvocation`, which the semantic codec does not accept. Presentation
options are separate. No environment, current directory, filesystem or process
API is consulted. Logical paths are shown without operational root expansion;
non-ASCII and control bytes in human output are escaped byte by byte.

PE image alignment follows the [Microsoft PE specification](https://learn.microsoft.com/en-us/windows/win32/debug/pe-format):
file alignment is a power of two from 512 to 65,536; section alignment fits
u32, is no smaller, and matches file alignment below the v1 x64 4 KiB page.
Export ordinals are PE-only; ELF visibility requests reject on PE.

`NativeToolchainProfile` declares runtime/floor, target/ABI, output set, logical
roots and files, ordered startup/end/default/runtime file schedule, tool rows
(role, logical root, relative path of the real file, size and SHA-256), ordered
default search roots (a declared root and an optional relative directory),
runtime contracts, entry/startup/image/interpreter/debug policies,
system-import map, 35 closed capability rows and nine hardening rows. The
output set includes the non-PIE dynamic executable (`DynamicExecutable`,
capability `OutputDynamic`), which needs an interpreter like a PIE executable.
Tool rows are keyed by id; search roots keep their search order, and a C-runtime
plan renders them as `-L` after the manifest's own. Every capability must occur
exactly once. Unknown versions, schema/helper identities, duplicate set keys,
missing runtime contracts and incompatible target/output/debug/CRT policies
reject. Each runtime family must select its dedicated v1 runtime contract;
compiler freestanding profiles also select the platform contract. Resolved
profile entry names and interpreter paths validate independently of whether
the chosen output uses those defaults, and a profile interpreter cannot refer
to itself. A supported row uses the `Implemented` reason and a known selected
runtime contract. Unsupported rows have a stable non-Implemented reason.
Hardening states preserve the distinct `Required`, `Off`, `Forbidden` intent.
V1 has no admitted feature-specific hardening proof: required rows serialize,
but semantic admission rejects them. A generic runtime ID cannot certify CFG,
CET, `/GS` or another hardening property; consumers need a dedicated versioned
feature contract rather than inferring proof from runtime availability.

The profile file schedule is ordered. A profile input event must match its
selected file, content identity and position and consumes that occurrence.
Selections may skip schedule entries, and repeated events require separate
matching occurrences. A CRT startup identifies a file in that schedule; `ProfileStartup` requires startup inputs. Executables require
an explicit entry policy. A freestanding executable requires the dedicated
`typelisp.compiler-startup.v1` contract; another selected runtime helper cannot
be relabeled as compiler startup. Non-freestanding
runtime files require exact content identities and a nonzero runtime floor.
V1 ordered file inputs admit object/archive/shared/import-library kinds. A
profile input may be as-needed (GNU ld/lld `--as-needed`: DT_NEEDED only when
it resolves a reference) only when its file is a shared object; its event
carries the same state, and the external plan brackets it with `--as-needed`
and `--no-as-needed`. An explicit interpreter's relative path is the runtime
PT_INTERP spelling `/` + relative, never a host path beneath its root binding.
A linker script needs a future typed contract rather than an opaque input option.

## API and classification

The modules have narrow responsibilities:

| Module | Responsibility |
| --- | --- |
| `native_link_manifest_types` | Closed v1 records and operational types |
| `native_link_manifest_builder` | Bounded event builder, explicit profile controls, dependency/artifact origins |
| `native_link_manifest_profiles` | Pure Linux/Windows freestanding constructors |
| `native_link_manifest_core` | Bounded semantic validation and backend representation decision |
| `native_link_manifest_budget` | Borrowed typed preflight before any owned codec clone |
| `native_link_manifest_wire` | `stdlib.serialize` strategy and byte-key order |
| `native_link_manifest_binary` | Bounded canonical framing and two-pass parser |
| `native_link_manifest_codec` | Typed records, declared-set normalization and profile digest |
| `native_link_manifest_render` | Bounded human tree renderer |
| `native_link_manifest` | Validated encode/decode/fingerprint/render boundary |

`encode`, `decode` and `fingerprint` require a complete valid semantic input.
The record codec primitives are lower-level shape/canonicality operations;
consumers use the public admission API before opening inputs or outputs.
`classify` returns a representation decision with stable diagnostics and a
separate content-closure requirement. Representation availability does not
certify a target writer or its output.

`ExternalCompatibilityArg` owns exactly one argv element. It is byte-exact,
including spaces, quoting, `@`, option-like text and control bytes other than
NUL. It is never split, interpreted as GNU/MSVC options, expanded as a response
file or shell command. Its presence requires explicit external compatibility;
internal and auto selection reject it with its original event ordinal.
External selection returns `ExternalAdapterAdmissionRequired`, including an
opaque-closure requirement. This is not permission for a sealed adapter to
accept it; #7423 can reject every opaque element.

The canonical link/profile digest is one child projection for #7494/#7266,
not a complete cache key. Consumers separately admit file/tool contents and
closure observations. Equivalent physical bindings are interchangeable only
for the same admitted closure. Canonical bytes cannot discover dependencies
hidden in an opaque argv element.

## Canonical wire bytes

All multi-byte integers are little-endian. The 32-byte header is:

| Offset | Bytes | Meaning |
| --- | --- | --- |
| 0 | 12 | ASCII `TLNATIVELINK` |
| 12 | 2 | Wire version 1 |
| 14 | 2 | Document kind: manifest 1, profile 2, combined input 3 |
| 16 | 8 | Exact body length, including root node header |
| 24 | 8 | Exact total node count, including root |

Each node has a u8 tag and u64 payload length, followed by exactly that payload:

| Tag | Payload |
| --- | --- |
| 0 | Null, zero bytes |
| 1 | One Boolean byte, exactly 0 or 1 |
| 2 | Eight-byte negative signed integer |
| 3 | Eight-byte unsigned integer; also all nonnegative signed values |
| 4 | Raw string bytes |
| 5 | u32 element count followed by nodes |
| 6 | u32 field count; each field is u32 key length, key bytes, node |

Record keys are strictly increasing unsigned byte strings. Enum records use
`tag` plus an ordered `payload` sequence; names are closed by the typed schema.
Integer decoding checks the destination width. No floating-point or unknown
field/enum encoding is admitted. Re-encoding after typed decode must reproduce
the exact input bytes, rejecting unknown fields and noncanonical set order.

Only declared sets sort: manifest roots; profile outputs, roots, files, runtime
IDs, import symbols, capability kinds and hardening features. Keys are their
logical IDs or unqualified enum tag bytes. Events and profile input schedules
retain order and duplicates. A profile identity is SHA-256 over its kind-2
canonical frame; the profile contains no circular self-digest. A semantic
fingerprint hashes the complete validated kind-3 frame.

The profile schema is version 2 (tool rows, search roots, the non-PIE
dynamic output and the as-needed state of a profile input); the manifest
schema stays version 1, its profile input event carrying the same state. Both accept extension
version 0 only. #8195's IFUNC contract,
final ELF loader policy, SFrame dialect and Windows fiber/CET runtime records
require an explicit version/extension design; no extra bytes or capability
proof are silently attached to the current versions.

## Bounds and diagnostics

Default wire limits are 32 MiB framed bytes, 262,144 nodes, depth 48, 16 MiB
aggregate strings, 64 fields per record, 256 MiB charged work and 512 MiB
charged retained storage. Typed preflight charges 4,096 per node and 256 per
string byte before cloning. Parser charges additionally cover framing and
container storage. These are conservative v1 operation budgets, not process
RSS or arena page-commit measurements. Hard process-tree caps remain necessary
for tests and compiler work.

Semantic limits add 16,384 events, nesting 64, 256 diagnostic slots and 16,384
bytes per opaque argv element. Invalid limits reject. Full binary preflight
precedes input-sized retained allocation, using subtraction for ranges and
checked counts; construction repeats the same scan over immutable input. The first pass reserves
the second pass's charged work before any input-sized construction.
Validation charges semantic scans as they run, including repeated table
lookups and their string comparisons.
The profile input/file join is built once after preflight and reused for all
events, bounding profile references without a repeated three-way search.
Diagnostics follow header/profile/event order. Profile-digest and reserved-built-in
identity checks remain independent of other semantic errors; only a resource
stop prevents further traversal. A zero diagnostic limit still
retains failure and truncation. `complete=false` marks a resource/limit stop;
ordinary semantic errors do not hide independent backend-selection reasons.

## Built-ins and tests

Both reserved built-in IDs require the exact normalized v1 profile record.
They support relocatable, static-archive and freestanding-static executable
outputs, compiler `_tl_start`, and explicit compiler runtime contracts. They
have no roots, startup/end/default files, C runtime archives or interpreter.

Linux identifies compiler startup, TypeLisp runtime and Linux syscalls. The
closed executable route uses the v1 semantic ELF build ID and
section collection policy. The manifest orders the generated object first,
then the optional hydrated stdlib archive. Both use compiler-assigned logical
file identities. The driver binds their physical files and output path for the
invocation. Content closure follows structural admission.

Windows preserves console and 256 MiB stack reserve with no CRT or SDK import
archives. The historical 12-function list predates the closed PE linker. The
profile carries its current named provider map. There are 14 compiler runtime
bindings, including `GetLastError` and the startup-profile-only
`QueryPerformanceCounter`. The PE linker also admits 88 named kernel32
providers for the stdlib, CLI and TLCI runtime. These include the process
containment APIs, `GetFileSizeEx` for bounded capture,
`GetFileInformationByHandle` for locked checkout verification, and
`GetConsoleCP` and `SetConsoleCtrlHandler` for publication cancellation. The
ntdll providers include `NtCreateFile`, `NtMapViewOfSection` and
`NtSetInformationFile` for the runtime and filesystem. The X.509 registry
reader uses `NtClose`, `NtEnumerateKey`, `NtOpenKeyEx`, `NtQueryValueKey`,
`RtlFormatCurrentUserKeyPath` and `RtlFreeUnicodeString`. The compiler's
direct extern admission is a separate compiler boundary. Provider availability
does not cause an import to be emitted.
Only live unresolved edges use the built-in map, and explicit short-import
archive members continue to carry their own providers. Unknown functions or
mismatched DLLs reject for a structured system import request.
Windows forbids ASLR in this profile. The v1 hardening rows express request
policy without attesting CFG, CET, `/GS` or delay-load support.

`src/tests/native_link_manifest_*` checks admission, scopes, all origin classes,
canonical sensitivity, exact bounds, declared-set equivalence and byte mutation
agreement with an independent bounded test decoder. Six byte-exact golden
frames and pinned SHA-256 identities in `tests/fixtures/native-link` were
constructed independently of the production codec. The TypeLisp test decoder
cross-checks their framing and bytes. Normal tests embed them and run no external
tool, SDK, registry, network or filesystem discovery. Intentional wire revisions
require an explicit version decision and independent decoder/golden review.
