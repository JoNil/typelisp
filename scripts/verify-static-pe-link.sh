#!/bin/sh
# Link through the public driver. LLVM and native Windows execution inspect
# the already published files outside the denied build environment.
set -eu
ROOT=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
TL=${TYPELISP_BIN:?compiler required}
case "$TL" in /*|?:/*) ;; *) TL="$ROOT/$TL";; esac
WORK=target/exp/static-pe
mkdir -p "$WORK"
RUN=$(mktemp -d "$WORK/run.XXXXXX")
. "$ROOT/scripts/lib-bounded-pool.sh"
. "$ROOT/scripts/lib-coff-archive.sh"
. "$ROOT/scripts/lib-pe-resources.sh"
BOUNDED_POOL_LABEL=static-pe
trap '
    if [ -n "${BOUNDED_POOL_PIDS:-}" ]; then
        bounded_pool_stop "$RUN/pool"
    fi
    rm -rf "$RUN"
' EXIT
trap 'exit 1' HUP INT TERM
mkdir "$RUN/no-tools"
case "$(uname -s)" in MINGW*|MSYS*|CYGWIN*) windows=1;; *) windows=0;; esac

# Ubuntu's versioned LLVM packages install the tools together under /usr/lib.
# Prefer the newest suite because llvm-lib before LLVM 17 writes GNU archives.
if [ "$windows" = 0 ] && ! command -v llvm-readobj >/dev/null 2>&1; then
    for reader in $(printf '%s\n' /usr/lib/llvm-*/bin/llvm-readobj | LC_ALL=C sort -Vr); do
        if [ -x "$reader" ]; then
            PATH="${reader%/*}:$PATH"
            break
        fi
    done
fi
if ! command -v llvm-readobj >/dev/null 2>&1; then
    echo 'Win64 PE verification requires llvm-readobj. Install LLVM or add its bin directory to PATH.' >&2
    exit 127
fi

build() {
    events=$1
    shift
    PATH="$ROOT/$RUN/no-tools" TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build "$@" \
        --target windows-x86_64 --message-format json > "$RUN/$events.events" || { cat "$RUN/$events.events" >&2; return 1; }
    grep -F '"tool":"typelisp-static-pe-v1","exit_code":0' "$RUN/$events.events" >/dev/null ||
        { cat "$RUN/$events.events" >&2; return 1; }
}

execute() {
    if [ "$windows" = 1 ]; then
        status=0
        "$1" || status=$?
        [ "$status" = 42 ] || { echo "$1 returned $status" >&2; exit 1; }
    fi
}

# A closed package dependency supplies a real indexed .lib in the normal
# package transaction. A fresh build must reuse the verified output.
write_package() {
    mkdir -p "$1/src" "$1/dep/src"
    cat > "$1/typelisp.pkg" <<'PKG'
(package (name "pe_app") (version "0.1.0") (kind "bin") (entry "src/app.tl")
  (dependencies (dep "dep")))
PKG
    cat > "$1/dep/typelisp.pkg" <<'PKG'
(package (name "pe_dep") (version "0.1.0") (kind "lib") (entry "src/lib.tl"))
PKG
    printf '%s\n' '(define (answer [x : i64]) : i64 (+ x 1))' > "$1/dep/src/lib.tl"
    printf '%s\n' '(import dep.src.lib as dep)' '(define (main) : i64 (dep.answer 41))' > "$1/src/app.tl"
}

check_package() {
    write_package "$RUN/pkg"
    build package --manifest-path "$RUN/pkg/typelisp.pkg" --no-prebuilt-stdlib
    execute "$RUN/pkg/target/dev/pe_app.exe"
    PATH="$ROOT/$RUN/no-tools" TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build \
        --manifest-path "$RUN/pkg/typelisp.pkg" --no-prebuilt-stdlib --target windows-x86_64 --message-format json > "$RUN/fresh"
    grep -F '"state":"fresh"' "$RUN/fresh" >/dev/null || { cat "$RUN/fresh" >&2; exit 1; }
}

# Request a real standard library call whose definition lives in the archive.
# The Windows host can produce the native TLCI companion: its bootstrap
# installs the compiler's sysroot beside it, and a bare compiler builds its
# own. Linux cross runs can use the matching Windows-target sysroot when one
# is installed.
sysroot=${TYPELISP_PE_TEST_SYSROOT:-}
build_sysroot=0
if [ "$windows" = 1 ]; then
    sysroot=$(cygpath -am "${TL%/*}")
    if [ ! -s "$sysroot/lib/x86_64-pc-windows-msvc/stdlib.tli" ] ||
        [ ! -s "$sysroot/lib/x86_64-pc-windows-msvc/libstdlib.a" ]; then
        sysroot="$RUN/sysroot"
        build_sysroot=1
    fi
fi
check_hydrated() {
    cat > "$RUN/hydrated.tl" <<'SRC'
(import stdlib.string)
(define (main) : i64 (+ 38 (string.index-of-byte "hello" 0 (cast 111 : u8))))
SRC
    printf '%s|%s|%s\n' "$RUN/hydrated.tl" "$RUN/hydrated.obj" "$RUN/hydrated.s" > "$RUN/hydrated.jobs"
    "$TL" compile --batch "$RUN/hydrated.jobs" --windows-coff-plan "$RUN/hydrated.plan" --target windows-x86_64 --sysroot "$sysroot"
    tr -d '\r' < "$RUN/hydrated.plan" | grep -F '|none|stdlib-archive' >/dev/null
    llvm-nm -u "$RUN/hydrated.obj" | grep -F '_tl_stdlib_string_stdlib_string_index_of_byte' >/dev/null
    llvm-nm --defined-only "$RUN/hydrated.obj" | grep -F ' _tl_start' >/dev/null
    build hydrated "$RUN/hydrated.tl" --sysroot "$sysroot" -o "$RUN/hydrated.exe"
    execute "$RUN/hydrated.exe"
    build hydrated-debug "$RUN/hydrated.tl" --sysroot "$sysroot" --debug --link-explain "$RUN/debug.map" -o "$RUN/hydrated-debug.exe"
    if grep -F 'embedded Win64 runtime' "$RUN/debug.map"; then exit 1; fi
    execute "$RUN/hydrated-debug.exe"
}

# Reading stdin takes the stdin lock, whose imports the internal linker has to
# know: with every host linker denied there is no fallback.
check_stdin() {
    cat > "$RUN/stdin.tl" <<'SRC'
(import stdlib.byte_buf)
(import stdlib.io)
(define (main) : i64
  (let
    [total : i64 0]
    (while (not (io.stdin-at-eof?))
      (let
        [line : byte_buf.ByteBuf (io.read-stdin-line)]
        (set! total (+ (* total 10) (byte_buf.len (& line))))))
    total))
SRC
    build stdin "$RUN/stdin.tl" --no-prebuilt-stdlib -o "$RUN/stdin.exe"
    llvm-readobj --coff-imports "$RUN/stdin.exe" > "$RUN/stdin.imports"
    awk '
        BEGIN {
            n = split("AcquireSRWLockExclusive ReleaseSRWLockExclusive", names)
            for (i = 1; i <= n; i++) required[names[i]] = 1
        }
        $1 == "Name:" { dll = tolower($2) }
        $1 == "Symbol:" && $2 in required {
            seen[$2]++
            if (dll != "kernel32.dll") wrong = 1
        }
        $1 == "Symbol:" && ($2 == "CreateSemaphoreA" || $2 == "ReleaseSemaphore") {
            forbidden = 1
        }
        END {
            for (name in required) {
                if (seen[name] != 1) {
                    print "expected one import for " name
                    wrong = 1
                }
            }
            if (forbidden) {
                print "unexpected semaphore import"
                wrong = 1
            }
            exit wrong
        }
    ' "$RUN/stdin.imports"
    printf 'four\nto' > "$RUN/stdin.in"
    execute "$RUN/stdin.exe" < "$RUN/stdin.in"
}

# Keep both generations ordered while overlapping them with the independent
# jobs. Each package, binary and event stream has one writer.
check_generations() (
    set -- src/main.tl --no-prebuilt-stdlib --cfg windows --cfg target-windows --cfg os-windows \
        --stdlib-root stdlib --stdlib-root src --cfg compiler-build-identity --cfg embedded-stdlib-tlci --opt-level 2
    build gen1 "$@" -o "$RUN/gen1.exe"
    TL="$ROOT/$RUN/gen1.exe"
    build gen2 "$@" -o "$RUN/gen2.exe"
    cmp "$RUN/gen1.exe" "$RUN/gen2.exe"
)

# --debug alone links internally: build() denies every host linker and
# requires the typelisp-static-pe-v1 event.
cat > "$RUN/debug.tl" <<'SRC'
(define (answer [x : i64]) : i64
  (+ x 1))
(define (main) : i64 (answer 41))
SRC
check_debug() {
    dir=$1
    shift
    mkdir -p "$RUN/$dir"
    build "$dir" "$RUN/debug.tl" --no-prebuilt-stdlib --debug -o "$RUN/$dir/app.exe" "$@"
}

# Detect an LLVM archiver that writes a COFF second linker member once before
# starting the pool so every worker inherits the same prefix.
mkdir -p "$RUN/probe"
printf '.text\n.globl p\np: retq\n' > "$RUN/probe/p.s"
clang --target=x86_64-pc-windows-msvc -c "$RUN/probe/p.s" -o "$RUN/probe/p.obj"
archive_prefix=
if ! write_coff_archive "$archive_prefix" "$RUN/probe" p.lib p.obj; then
    found=0
    for suite in /usr/lib/llvm-*/bin; do
        if [ -d "$suite" ] && write_coff_archive "$suite/" "$RUN/probe" p.lib p.obj; then
            archive_prefix="$suite/"
            found=1
            break
        fi
    done
    if [ "$found" = 0 ]; then
        echo 'Win64 PE verification requires an LLVM archiver that writes a COFF second linker member.' >&2
        exit 1
    fi
fi

check_resource_pair() {
    "$TL" build tools/pe-static-oracle/resource-pair.tl --opt-level 2 --no-prebuilt-stdlib \
        --stdlib-root stdlib --stdlib-root src -o "$RUN/resource-pair.exe"
    "$RUN/resource-pair.exe"
}

check_debug_verify() {
cmp "$RUN/main.exe" "$RUN/again.exe"
execute "$RUN/main.exe"
scripts/verify-pe-debug-build.sh "$ROOT/$RUN"
# The PDB is replaced first. When the image cannot follow, the previous PDB
# returns, or the new one goes when there was none.
for previous in old ''; do
    rm -rf "$RUN/blocked"
    mkdir -p "$RUN/blocked/app.exe"
    : > "$RUN/blocked/app.exe/occupied"
    [ -z "$previous" ] || printf '%s\n' "$previous" > "$RUN/blocked/app.pdb"
    if PATH="$ROOT/$RUN/no-tools" TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build \
        "$RUN/debug.tl" --no-prebuilt-stdlib --debug --target windows-x86_64 -o "$RUN/blocked/app.exe" \
        > "$RUN/blocked.log" 2>&1; then
        echo 'debug build replaced a blocked image' >&2
        exit 1
    fi
    if [ -n "$previous" ]; then
        [ "$(cat "$RUN/blocked/app.pdb")" = "$previous" ] ||
            { cat "$RUN/blocked.log" >&2; echo 'blocked debug build did not restore the previous PDB' >&2; exit 1; }
    else
        test ! -e "$RUN/blocked/app.pdb" ||
            { cat "$RUN/blocked.log" >&2; echo 'blocked debug build left a new PDB' >&2; exit 1; }
    fi
    if ls -A "$RUN/blocked" | grep -F .typelisp-link; then
        echo 'blocked debug build left link temporaries' >&2
        exit 1
    fi
done
execute "$RUN/debug-a/app.exe"
execute "$RUN/debug-o2/app.exe"
execute "$RUN/pkgd/target/release/pe_app.exe"
llvm-readobj --file-headers --unwind --coff-imports --coff-resources "$RUN/main.exe" > "$RUN/readobj"
for expected in 'RuntimeFunction {' 'Name: kernel32.dll' 'Symbol: ExitProcess' 'Total Number of Resources: 1' \
    'Type: MANIFEST (ID 24)' 'Name: (ID 1)' 'Language: (ID 1033)' \
    IMAGE_DLL_CHARACTERISTICS_NX_COMPAT; do
    grep -F "$expected" "$RUN/readobj" >/dev/null || { echo "main.exe lacks '$expected' in llvm-readobj" >&2; exit 1; }
done
if grep -E 'DYNAMIC_BASE|HIGH_ENTROPY_VA|GUARD_CF' "$RUN/readobj"; then
    echo 'main.exe sets a DLL characteristic the static image must not claim' >&2
    exit 1
fi
}

# Root the process runtime through a bounded capture of a real contained child.
check_process() {
cat > "$RUN/process.tl" <<'SRC'
(import stdlib.io)
(import stdlib.process)
(define (main) : i64
  (when (> (io.arg-count) 1) (return 42))
  (let
    [limits : process.ProcessCaptureLimits
      (match (process.capture-limits 64 64 (process.FailAndTerminate))
        [(process.OkProcessCaptureLimits value) value]
        [_ (io.panic "invalid capture limits")])]
    (match (process.start-bounded
      (process.command (io.arg 0) (process.args-single "child"))
      (& limits))
      [(process.OkProcessChild child)
        (with
          ([owner child process.cleanup-process-child])
          (match (process.wait-for-capture (&mut owner) 10000)
            [(process.ProcessCaptureReady output) output.status]
            [_ (io.panic "bounded capture failed")]))]
      [(process.ErrProcessChild error) (io.panic (process.error-message error))])))
SRC
build process "$RUN/process.tl" --no-prebuilt-stdlib --stdlib-root stdlib \
    --cfg windows --cfg target-windows --cfg os-windows -o "$RUN/process.exe"
llvm-readobj --coff-imports "$RUN/process.exe" > "$RUN/process.imports"
awk '
    BEGIN {
        n = split("CreateJobObjectA GetFileSizeEx GetTickCount64 IsProcessInJob OpenProcess QueryInformationJobObject ReOpenFile ResumeThread SetInformationJobObject TerminateJobObject", names)
        for (i = 1; i <= n; i++) required[names[i]] = 1
    }
    $1 == "Name:" { dll = tolower($2) }
    $1 == "Symbol:" && $2 in required { seen[$2]++; if (dll != "kernel32.dll") wrong = 1 }
    END {
        for (name in required) if (seen[name] != 1) { print "expected one import for " name; wrong = 1 }
        exit wrong
    }
' "$RUN/process.imports"
execute "$RUN/process.exe"
}

# A host-native test access point admits the ordinary COFF wire format. The
# public compiler still supplies the normal entry and source-route fixtures.
check_tls() {
TLS="$RUN/tls"
mkdir -p "$TLS"
printf '%s|%s|%s\n' tests/integration/hello.tl "$TLS/main.obj" "$TLS/main.s" > "$TLS/jobs"
"$TL" compile --batch "$TLS/jobs" --windows-coff-plan "$TLS/plan" --no-prebuilt-stdlib --target windows-x86_64
"$RUN/oracle.exe" --mutations "$TLS/main.obj"
clang --target=x86_64-pc-windows-msvc -c tools/pe-static-oracle/static-tls.s -o "$TLS/tls.obj"
"$RUN/oracle.exe" "$TLS/tls.obj" "$TLS/tls.exe"
"$RUN/oracle.exe" --mutations "$TLS/tls.obj"
llvm-readobj --coff-tls-directory --unwind "$TLS/tls.exe" > "$TLS/tls.txt"
grep -F 'SizeOfZeroFill: 0x0' "$TLS/tls.txt" >/dev/null
tls_start=$(awk '/StartAddressOfRawData:/ { print $2 }' "$TLS/tls.txt")
tls_end=$(awk '/EndAddressOfRawData:/ { print $2 }' "$TLS/tls.txt")
[ $((tls_end - tls_start)) -ge 8 ]
execute "$TLS/tls.exe"

# The MSVC tlssup convention: the image consumes the object's `_tls_used`
# and fills in its alignment nibble. lld-link (always present on Windows)
# links the same object; both directories agree on zero fill, alignment and
# callbacks. The template lengths differ: lld moves the uninitialized
# `.tls$Z` past `_tls_end`, while the internal linker keeps `$` order.
clang --target=x86_64-pc-windows-msvc -Wa,-defsym,msvc_tls=1 -c tools/pe-static-oracle/static-tls.s -o "$TLS/tls-msvc.obj"
"$RUN/oracle.exe" "$TLS/tls-msvc.obj" "$TLS/tls-msvc.exe"
execute "$TLS/tls-msvc.exe"
tls_shape() {
    llvm-readobj --coff-tls-directory "$1" |
        awk '/SizeOfZeroFill:|IMAGE_SCN_ALIGN|AddressOfCallBacks: 0x0$/ { $1 = $1; print }'
}
if command -v lld-link >/dev/null 2>&1; then
    lld-link -nologo -entry:_tl_start -subsystem:console -nodefaultlib -dynamicbase:no \
        -force:unresolved "$TLS/tls-msvc.obj" "-out:$TLS/tls-msvc-lld.exe" \
        > "$TLS/tls-msvc-lld.log" 2>&1 || { cat "$TLS/tls-msvc-lld.log" >&2; exit 1; }
    tls_shape "$TLS/tls-msvc.exe" > "$TLS/tls-msvc.shape"
    tls_shape "$TLS/tls-msvc-lld.exe" > "$TLS/tls-msvc-lld.shape"
    diff -u "$TLS/tls-msvc-lld.shape" "$TLS/tls-msvc.shape"
    grep -F IMAGE_SCN_ALIGN_16BYTES "$TLS/tls-msvc.shape" >/dev/null
elif [ "$windows" = 1 ]; then
    echo 'Windows PE TLS verification requires lld-link.' >&2
    exit 127
fi

# Dynamic-base builds of both conventions: the loader rebases every TLS
# directory VA and callback row through `.reloc`.
for tls in tls tls-msvc; do
    "$RUN/oracle.exe" --dynamic "$TLS/$tls.obj" "$TLS/$tls-dynamic.exe"
    llvm-readobj --file-headers --coff-basereloc "$TLS/$tls-dynamic.exe" > "$TLS/$tls-dynamic.txt"
    grep -F IMAGE_DLL_CHARACTERISTICS_DYNAMIC_BASE "$TLS/$tls-dynamic.txt" >/dev/null
    grep -F 'Type: DIR64' "$TLS/$tls-dynamic.txt" >/dev/null
    execute "$TLS/$tls-dynamic.exe"
done

# Only the entry reference extracts the TLS member. Its prevailing callback
# slot must keep the separately discardable callback code alive. The other
# member contains a callback slot too, but has no live archive demand.
cat > "$TLS/tls-start.s" <<'ASM'
.text
.globl _tl_start
_tl_start: jmp tls_entry
noop: retq
.section .CRT$XLC,"dr",discard,competing_slot
.globl competing_slot
competing_slot: .quad noop
ASM
cat > "$TLS/unused-member.s" <<'ASM'
.section .CRT$XLC,"dr",discard,unused_slot
.globl unused_slot
unused_slot:
    .quad missing_callback
ASM
clang --target=x86_64-pc-windows-msvc -c "$TLS/unused-member.s" -o "$TLS/unused-member.obj"
clang --target=x86_64-pc-windows-msvc -c "$TLS/tls-start.s" -o "$TLS/tls-start.obj"
clang --target=x86_64-pc-windows-msvc -Wa,-defsym,archive_tls=1 \
    -c tools/pe-static-oracle/static-tls.s -o "$TLS/tls-archive-member.obj"
write_coff_archive "$archive_prefix" "$TLS" tls.lib tls-archive-member.obj unused-member.obj
"$RUN/oracle.exe" --archive-padding "$TLS/tls.lib"
"$RUN/oracle.exe" "$TLS/tls-start.obj" "$TLS/tls-archive.exe" "$TLS/tls.lib"
llvm-readobj --coff-tls-directory --sections "$TLS/tls-archive.exe" > "$TLS/tls-archive.txt"
grep -E 'AddressOfCallBacks: 0x[1-9a-fA-F]' "$TLS/tls-archive.txt" >/dev/null
# Three prevailing slots and the terminator occupy exactly 32 bytes.
awk '/Name: \.CRT / { crt=1; next } crt && /VirtualSize:/ { ok=($2=="0x20"); crt=0 } END { exit !ok }' "$TLS/tls-archive.txt"
execute "$TLS/tls-archive.exe"
}

check_sysroot_arena() {
    SA="$RUN/sysroot-arena"
    mkdir -p "$SA/arena/src"
    cat > "$SA/reader.s" <<'ASM'
    .text
    .globl probe
probe:
    movq __tl_global_aggregate_arena(%rip), %rax
    retq
ASM
    cat > "$SA/data.s" <<'ASM'
    .data
    .globl __tl_global_aggregate_arena
__tl_global_aggregate_arena:
    .quad 42
ASM
    for part in reader data; do
        clang --target=x86_64-pc-windows-msvc -c "$SA/$part.s" -o "$SA/$part.obj"
    done
    write_coff_archive "$archive_prefix" "$SA" separate.lib reader.obj data.obj
    cat > "$SA/arena/typelisp.pkg" <<'PKG'
(package (name "arenauser") (version "1") (kind staticlib) (entry "src/lib.tl"))
PKG
    cat > "$SA/arena/src/lib.tl" <<'SRC'
(define (probe) (:export-symbol "probe") : i64 42)
(define (other) (:export-symbol "__tl_global_aggregate_arena") : i64 7)
SRC
    cat > "$SA/arena-user.tl" <<'SRC'
(import stdlib.io)
(unsafe (extern (probe) : i64))
(define (main) : i64 (if (= (io.arg-count) 1) (unsafe (probe)) 0))
SRC
    for level in 1 s; do
        "$TL" build --manifest-path "$SA/arena/typelisp.pkg" --target windows-x86_64 --sysroot "$sysroot" --opt-level "$level"
        for lib in separate arenauser; do
            name="$lib-$level"
            build "$name" "$SA/arena-user.tl" --sysroot "$sysroot" --opt-level "$level" \
                --link-search "$ROOT/$SA" --link-search "$ROOT/$SA/arena/target/dev" --link-lib "$lib" \
                --link-explain "$SA/$name.map" -o "$SA/$name.exe"
            grep -F 'live .text in embedded Win64 runtime: root: entry point' "$SA/$name.map" >/dev/null
            grep -F 'live .pdata in embedded Win64 runtime: associated section' "$SA/$name.map" >/dev/null
            execute "$SA/$name.exe"
        done
        grep -F 'for `__tl_global_aggregate_arena`: loaded' "$SA/separate-$level.map" >/dev/null
        build "global-$level" tests/integration/global_aggregate_storage_threads.tl --sysroot "$sysroot" \
            --opt-level "$level" --link-explain "$SA/global-$level.map" -o "$SA/global-$level.exe"
        grep -F 'live .text in embedded Win64 runtime: root: entry point' "$SA/global-$level.map" >/dev/null
        execute "$SA/global-$level.exe"
    done
    cat > "$SA/local.tl" <<'SRC'
(import stdlib.io)
(unsafe (extern used (:symbol "tl-boot-off") : i64))
(define (main) : i64 (if (and (= (io.arg-count) 1) (> (unsafe used) 0)) 42 1))
SRC
    build local "$SA/local.tl" --sysroot "$sysroot" -o "$SA/local.exe"
    execute "$SA/local.exe"
    cat > "$SA/duplicate.tl" <<'SRC'
(import stdlib.io)
(define (probe) (:export-symbol "tl_boot_pool") : i64 42)
(define (main) : i64 (if (= (io.arg-count) 1) (probe) 0))
SRC
    if "$TL" build "$SA/duplicate.tl" --target windows-x86_64 --sysroot "$sysroot" \
        -o "$SA/duplicate.exe" > "$SA/duplicate.log" 2>&1; then exit 1; fi
    grep -F 'error[E0730]' "$SA/duplicate.log" >/dev/null
    grep -F 'duplicate assembly label: tl_boot_pool' "$SA/duplicate.log" >/dev/null
}

# Both SDK members come from the same kernel32 import library. Only the
# exclusive lock is used, once through its thunk and once through the IAT.
check_imports() {
IMP="$RUN/imports"
mkdir -p "$IMP"
llvm-ar rcs "$IMP/imports.lib" src/tests/fixtures/coff_import_amd64/sdk-acquire-exclusive.bin \
    src/tests/fixtures/coff_import_amd64/sdk-acquire-shared.bin
cat > "$IMP/imports.s" <<'ASM'
.bss
.p2align 3
lock1: .space 8
lock2: .space 8
.ifdef common_import
.comm AcquireSRWLockExclusive,8
.endif
.text
.globl _tl_start
.seh_proc _tl_start
_tl_start:
    subq $40, %rsp
    .seh_stackalloc 40
    .seh_endprologue
    leaq lock1(%rip), %rcx
    call *__imp_AcquireSRWLockExclusive(%rip)
    leaq lock2(%rip), %rcx
    call AcquireSRWLockExclusive
    movl $42, %ecx
    call ExitProcess
    int3
.seh_endproc
ASM
clang --target=x86_64-pc-windows-msvc -c "$IMP/imports.s" -o "$IMP/imports.obj"
"$RUN/oracle.exe" "$IMP/imports.obj" "$IMP/imports.exe" "$IMP/imports.lib"
llvm-readobj --coff-imports "$IMP/imports.exe" > "$IMP/imports.txt"
[ "$(grep -c 'Symbol: AcquireSRWLockExclusive' "$IMP/imports.txt")" = 1 ]
if grep -F 'Symbol: AcquireSRWLockShared' "$IMP/imports.txt"; then exit 1; fi
execute "$IMP/imports.exe"

# Visit the direct call while its symbol is still common. Extracting the
# IAT for the independent call must activate the replacement import thunk.
clang --target=x86_64-pc-windows-msvc -Wa,-defsym,common_import=1 -c "$IMP/imports.s" -o "$IMP/import-replace.obj"
"$RUN/oracle.exe" "$IMP/import-replace.obj" "$IMP/import-replace.exe" "$IMP/imports.lib"
execute "$IMP/import-replace.exe"
}

# One archive member supplies a required function, a larger common, and
# competing code. Check which unwind rows survived archive extraction.
check_codeview() {
clang --target=x86_64-pc-windows-msvc -c tools/pe-static-oracle/comdat.S -o "$RUN/root.obj"
clang --target=x86_64-pc-windows-msvc -DARCHIVE_MEMBER -c tools/pe-static-oracle/comdat.S -o "$RUN/member.obj"
llvm-ar rcsD "$RUN/comdat.lib" "$RUN/member.obj"
"$RUN/oracle.exe" "$RUN/root.obj" "$RUN/comdat.exe" "$RUN/comdat.lib"
llvm-readobj --unwind "$RUN/comdat.exe" > "$RUN/comdat.txt"
[ "$(grep -c 'RuntimeFunction {' "$RUN/comdat.txt")" = 2 ]
grep -F 'ALLOC_SMALL size=8' "$RUN/comdat.txt" >/dev/null
grep -F 'ALLOC_SMALL size=40' "$RUN/comdat.txt" >/dev/null
execute "$RUN/comdat.exe"

clang --target=x86_64-pc-windows-msvc -DCODEVIEW -c tools/pe-static-oracle/comdat.S -o "$RUN/cv-root.obj"
clang --target=x86_64-pc-windows-msvc -DCODEVIEW -DARCHIVE_MEMBER -c tools/pe-static-oracle/comdat.S -o "$RUN/cv-member.obj"
cat > "$RUN/cv-unselected.s" <<'ASM'
.text
.globl unselected_cv
unselected_cv: retq
.section .debug$S,"dr"
.long 0
ASM
clang --target=x86_64-pc-windows-msvc -c "$RUN/cv-unselected.s" -o "$RUN/cv-unselected.obj"
write_coff_archive "$archive_prefix" "$RUN" cv-comdat.lib cv-member.obj cv-unselected.obj
scripts/verify-pe-codeview-lines.sh "$TL" "$ROOT/$RUN"
}

# Edges are visited in reverse relocation order. The load first selects a
# common. The independent call then extracts its strong COMDAT replacement,
# whose pointer requires a further library member.
check_replace() {
REP="$RUN/replace"
mkdir -p "$REP"
cat > "$REP/replace-root.s" <<'ASM'
.comm slot,8
.text
.globl _tl_start
_tl_start:
    subq $40, %rsp
    call pull
    movq slot(%rip), %rcx
    movl (%rcx), %eax
    addq $40, %rsp
    retq
ASM
cat > "$REP/replace-member.s" <<'ASM'
.text
.globl pull
pull: retq
.section .rdata$slot,"dr",discard,slot
.globl slot
slot: .quad payload
ASM
printf '%s\n' '.data' '.globl payload' 'payload: .long 42' > "$REP/payload.s"
cat > "$REP/unused-member.s" <<'ASM'
.section .CRT$XLC,"dr",discard,unused_slot
.globl unused_slot
unused_slot:
    .quad missing_callback
ASM
for part in replace-root replace-member payload unused-member; do
    clang --target=x86_64-pc-windows-msvc -c "$REP/$part.s" -o "$REP/$part.obj"
done
llvm-ar rcsD "$REP/replace.lib" "$REP/replace-member.obj" "$REP/payload.obj" "$REP/unused-member.obj"
"$RUN/oracle.exe" "$REP/replace-root.obj" "$REP/replace.exe" "$REP/replace.lib"
execute "$REP/replace.exe"
}

# Feed an unsorted runtime-function table with an ordinary section symbol
# relocation. The linked rows must satisfy both the final verifier and LLVM.
check_pdata() {
PD="$RUN/pdata"
mkdir -p "$PD"
cat > "$PD/reverse.s" <<'ASM'
.text
.globl _tl_start
_tl_start:
    movl $42, %eax
    retq
first_end:
second:
    retq
second_end:
.section .xdata,"dr"
.p2align 2
leaf:
    .byte 1,0,0,0
.section .pdata,"dr"
second_row:
    .rva second, second_end, leaf
    .rva _tl_start, first_end, leaf
ASM
clang --target=x86_64-pc-windows-msvc -c "$PD/reverse.s" -o "$PD/reverse.obj"
"$RUN/oracle.exe" "$PD/reverse.obj" "$PD/sorted.exe"
llvm-readobj --unwind "$PD/sorted.exe" > "$PD/sorted.txt"
[ "$(grep -c 'RuntimeFunction {' "$PD/sorted.txt")" = 2 ]
execute "$PD/sorted.exe"

cp "$RUN/main.exe" "$PD/preserved.exe"
cp "$PD/reverse.s" "$PD/row-pointer.s"
printf '%s\n' '.data' '.quad second_row' >> "$PD/row-pointer.s"
clang --target=x86_64-pc-windows-msvc -c "$PD/row-pointer.s" -o "$PD/row-pointer.obj"
if "$RUN/oracle.exe" "$PD/row-pointer.obj" "$PD/preserved.exe" 2>"$PD/row-pointer.log"; then exit 1; fi
grep -F 'address relocation into sorted .pdata' "$PD/row-pointer.log" >/dev/null
cmp "$RUN/main.exe" "$PD/preserved.exe"
}

# Windows walks (RtlCaptureStackBackTrace) and dispatches an exception
# (ud2 caught by an EHANDLER frame, also inside a TLS callback) through the
# image's exception directory: framed and saved-register frames, a chained
# record, and a clang-cl /O2 /GS C frame. It also dispatches single-step
# traps from inside an epilog and unwinds epilog addresses with
# RtlVirtualUnwind, which kernel32.lib supplies. The decoded unwind records
# match lld-link's for the same inputs. C sources are written here.
check_unwind() {
UW="$RUN/unwind"
mkdir -p "$UW"
cat > "$UW/unwind-c.c" <<'C'
typedef int (*step)(char *);
int c_frame(step next) {
    char buf[64];
    for (int i = 0; i < 64; i++) buf[i] = (char)i;
    int r = next(buf);
    return r + buf[63] - 63;
}
C
clang --target=x86_64-pc-windows-msvc -c tools/pe-static-oracle/unwind.s -o "$UW/unwind.obj"
clang-cl --target=x86_64-pc-windows-msvc -nologo -c -O2 -GS -Zl "$UW/unwind-c.c" "-Fo$UW/unwind-c.obj"
llvm-ar rcsD "$UW/unwind-c.lib" "$UW/unwind-c.obj"
printf 'LIBRARY kernel32.dll\nEXPORTS\nRtlLookupFunctionEntry\nRtlVirtualUnwind\n' > "$UW/unwind-kernel32.def"
llvm-lib -nologo -machine:x64 "-def:$UW/unwind-kernel32.def" "-out:$UW/unwind-kernel32.lib"
"$RUN/oracle.exe" "$UW/unwind.obj" "$UW/unwind.exe" "$UW/unwind-c.lib" "$UW/unwind-kernel32.lib"
lld-link -nologo -entry:_tl_start -subsystem:console -nodefaultlib -dynamicbase:no -force:unresolved \
    "$UW/unwind.obj" "$UW/unwind-c.lib" "$UW/unwind-kernel32.lib" "-out:$UW/unwind-lld.exe" > "$UW/unwind-lld.log" 2>&1 ||
    { cat "$UW/unwind-lld.log" >&2; exit 1; }
unwind_records() {
    llvm-readobj --unwind "$1" | tr -d '\r' | grep -vE 'Address|Handler:|^File:|^Format:|^Arch:'
}
unwind_records "$UW/unwind.exe" > "$UW/unwind.records"
unwind_records "$UW/unwind-lld.exe" > "$UW/unwind-lld.records"
diff -u "$UW/unwind-lld.records" "$UW/unwind.records"
[ "$(grep -c 'RuntimeFunction {' "$UW/unwind.records")" = 10 ]
grep -F 'Chained {' "$UW/unwind.records" >/dev/null
grep -F 'ExceptionHandler (0x1)' "$UW/unwind.records" >/dev/null
execute "$UW/unwind.exe"
}

# Native libraries link in the order they are named (#7421, SPEC 4.6): the first
# that defines a symbol supplies it, as in lld-link's link of the same inputs. A
# later library's member that defines it again is a duplicate, which the
# internal linker leaves to the host linker. A compiled `.res` file named as the
# first library never shifts the archive that the explanation or error names.
check_order() {
ORDER="$RUN/order"
mkdir -p "$ORDER"
order_library() {
    printf '%s' "$2" > "$ORDER/$1.c"
    clang-cl --target=x86_64-pc-windows-msvc -nologo -c -O2 -GS- -Zl "$ORDER/$1.c" "-Fo$ORDER/$1.obj"
    write_coff_archive "$archive_prefix" "$ORDER" "$1.lib" "$1.obj"
}
order_library first 'int f(void) { return 42; }'
order_library second 'int f(void) { return 7; }'
order_library both 'int f(void) { return 42; } int g(void) { return 0; }'
printf '%s\n' '(unsafe (extern (f) : i32))' '(define (main) : i64 (cast (unsafe (f)) : i64))' > "$ORDER/f.tl"
printf '%s\n' '(unsafe (extern (f) : i32))' '(unsafe (extern (g) : i32))' \
    '(define (main) : i64 (cast (+ (unsafe (g)) (unsafe (f))) : i64))' > "$ORDER/fg.tl"
printf '%s\n' '(unsafe (extern (f) : i32))' '(unsafe (extern (g) : i32))' \
    '(define (main) : i64 (cast (+ (unsafe (f)) (unsafe (g))) : i64))' > "$ORDER/fg-rev.tl"
printf '%s\n' '(unsafe (extern (f) : i32))' '(unsafe (extern (g) : i32))' \
    '(define (f1) : i32 (unsafe (g)))' '(define (f2) : i32 (unsafe (f)))' \
    '(define (main) : i64 (cast (+ (f1) (f2)) : i64))' > "$ORDER/fg-multi.tl"
{ printf '\0\0\0\0\040\0\0\0\377\377\0\0\377\377\0\0'; head -c 16 /dev/zero; } > "$ORDER/resource.lib"
for libraries in 'first second' 'second first' 'both second'; do
    winner=${libraries% *}
    program=f
    [ "$winner" != both ] || program=fg
    build "order-$winner" "$ORDER/$program.tl" --no-prebuilt-stdlib --link-search "$ORDER" \
        --link-lib resource --link-lib "$winner" --link-lib "${libraries#* }" \
        --link-explain "$ORDER/$winner.txt" -o "$ORDER/$winner.exe"
    grep -F "$winner.lib member" "$ORDER/$winner.txt" | grep -F 'for `f`: loaded' >/dev/null ||
        { cat "$ORDER/$winner.txt" >&2; exit 1; }
    [ "$winner" = second ] || execute "$ORDER/$winner.exe"
done
for case in fg-rev fg-multi; do
    build "order-$case" "$ORDER/$case.tl" --no-prebuilt-stdlib --link-search "$ORDER" \
        --link-lib resource --link-lib both --link-lib second \
        --link-explain "$ORDER/$case.txt" -o "$ORDER/$case.exe"
    grep -F 'both.lib member' "$ORDER/$case.txt" >/dev/null &&
        ! grep -F 'second.lib member' "$ORDER/$case.txt" >/dev/null ||
        { cat "$ORDER/$case.txt" >&2; exit 1; }
    execute "$ORDER/$case.exe"
done
printf '    .globl _tl_start\n_tl_start:\n    jmp f\n' > "$ORDER/start.s"
"$TL" assemble "$ORDER/start.s" -o "$ORDER/start.obj" --target windows-x86_64
lld-link -nologo -entry:_tl_start -subsystem:console -nodefaultlib -dynamicbase:no \
    "$ORDER/start.obj" "$ORDER/second.lib" "$ORDER/first.lib" "-out:$ORDER/lld.exe" "-map:$ORDER/lld.map"
grep -F 'second.obj' "$ORDER/lld.map" >/dev/null
for case in fg fg-rev fg-multi; do
    if TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build "$ORDER/$case.tl" --target windows-x86_64 \
        --no-prebuilt-stdlib --link-search "$ORDER" --link-lib resource --link-lib second --link-lib both \
        -o "$ORDER/duplicate-$case.exe" 2> "$ORDER/duplicate-$case.log"; then
        echo "A symbol two native libraries define linked ($case)." >&2
        exit 1
    fi
    for text in 'duplicate symbol: "f"' 'first defined in second.lib member 2, again in both.lib member 2'; do
        grep -F "$text" "$ORDER/duplicate-$case.log" >/dev/null || { cat "$ORDER/duplicate-$case.log" >&2; exit 1; }
    done
done
}

# Windows resources merge with no resource compiler, converter or manifest
# tool in the link. llvm-rc compiles the `.res` inputs; the fixture object
# carries its own `.rsrc$01`/`.rsrc$02` tree; the linker adds its default
# manifest. The merged directory decodes like lld-link's for the same
# resources (lld-link takes the tree from `tree.res`, as it merges no object
# tree with `.res` files, and the manifest from `manifest.res`). Moving the
# tree to a `.res` file, reordering the inputs, or supplying the default
# manifest as an input resource instead leaves the image byte-identical; that
# last image is the drift check for `pe_manifest_res`, the copy every hand
# link of compiler output passes. A
# duplicate Type/Name/Language, the default manifest included, names every
# source. On Windows every resource is found through FindResourceExW with its
# exact bytes, and GetACP() is 65001 under the default manifest and not under
# a supplied one without the UTF-8 code page.
check_resources() {
RES="$RUN/resources"
mkdir "$RES"
pe_resource_inputs "$RES"
(cd "$RES" &&
    clang --target=x86_64-pc-windows-msvc -c "$ROOT/tools/pe-static-oracle/resources.s" -o tree.obj &&
    clang --target=x86_64-pc-windows-msvc -Wa,-defsym,no_tree=1 -c "$ROOT/tools/pe-static-oracle/resources.s" -o notree.obj &&
    clang --target=x86_64-pc-windows-msvc -Wa,-defsym,ansi=1 -c "$ROOT/tools/pe-static-oracle/resources.s" -o ansi.obj)
printf 'LIBRARY kernel32.dll\nEXPORTS\nExitProcess\nFindResourceExW\nGetACP\nLoadResource\nLockResource\nSizeofResource\n' \
    > "$RES/kernel32.def"
llvm-lib -nologo -machine:x64 "-def:$RES/kernel32.def" "-out:$RES/kernel32.lib"
"$RUN/oracle.exe" "$RES/tree.obj" "$RES/tree.exe" "$RES/app.res" "$RES/kernel32.lib"
"$RUN/oracle.exe" "$RES/notree.obj" "$RES/split.exe" "$RES/app.res" "$RES/tree.res" "$RES/kernel32.lib"
"$RUN/oracle.exe" "$RES/notree.obj" "$RES/reversed.exe" "$RES/tree.res" "$RES/app.res" "$RES/kernel32.lib"
"$RUN/oracle.exe" --no-manifest "$RES/tree.obj" "$RES/input.exe" "$RES/manifest.res" "$RES/app.res" "$RES/kernel32.lib"
for same in split reversed input; do
    cmp "$RES/tree.exe" "$RES/$same.exe"
done
lld-link -nologo -entry:_tl_start -subsystem:console -nodefaultlib -dynamicbase:no -manifest:no "$RES/notree.obj" \
    "$RES/app.res" "$RES/tree.res" "$RES/manifest.res" "$RES/kernel32.lib" "-out:$RES/lld.exe" > "$RES/lld.log" 2>&1 ||
    { cat "$RES/lld.log" >&2; exit 1; }
resource_tree() {
    llvm-readobj --coff-resources "$1" | tr -d '\r' | grep -vE '^File:|Base Table Address:|DataRVA:'
}
resource_tree "$RES/tree.exe" > "$RES/tree.txt"
resource_tree "$RES/lld.exe" > "$RES/lld.txt"
diff -u "$RES/lld.txt" "$RES/tree.txt"
grep -F 'Total Number of Resources: 11' "$RES/tree.txt" >/dev/null
rejected_link() {
    log=$1
    shift
    if "$RUN/oracle.exe" "$@" 2> "$RES/$log.log"; then
        echo "resource link $log succeeded" >&2
        exit 1
    fi
}
rejected_link twice "$RES/tree.obj" "$RES/twice.exe" "$RES/tree.res" "$RES/kernel32.lib"
rejected_link manifest-twice "$RES/tree.obj" "$RES/manifests.exe" "$RES/manifest.res" "$RES/kernel32.lib"
printf '<?xml version="1.0"?><!DOCTYPE assembly SYSTEM "x.dtd"><assembly/>' > "$RES/dtd.xml"
rejected_link dtd --manifest "$RES/dtd.xml" "$RES/tree.obj" "$RES/dtd.exe" "$RES/kernel32.lib"
expect_log() {
    grep -F "$2" "$RES/$1.log" >/dev/null || { cat "$RES/$1.log" >&2; exit 1; }
}
expect_log twice 'duplicate resource "ASM"/5/1033 in tree.res: ".res" at +0x20; primary object: ".rsrc$01" at +0x'
expect_log manifest-twice \
    'duplicate resource 24/1/1033 in manifest.res: ".res" at +0x20; default manifest: ".res" at +0x20'
expect_log dtd 'dtd.xml": supplied manifest declares a document type or entity'
"$RUN/oracle.exe" --manifest "$RES/ansi.xml" "$RES/ansi.obj" "$RES/ansi.exe" "$RES/app.res" "$RES/kernel32.lib"
execute "$RES/tree.exe"
execute "$RES/ansi.exe"
}

# Package-level `(link (windows-resources ...) (windows-manifest ...))`
# end-to-end checks: none, default, (file ...), (structured ...) (all 3
# execution levels, with/without active-code-page utf-8), single/multiple
# .res files, cross-package .res merge, pre-serialization RT_MANIFEST and
# duplicate-leaf conflicts, non-default dependency manifest rejection,
# invalid manifest/path/missing-.res diagnostics, and freshness invalidation
# when .res or .manifest bytes change. All run with external tools denied.
check_package_windows_resources() {
    PKG_RES="$RUN/pkg-res"
    PKG_RES_IN="$RUN/pkg-res-inputs"
    mkdir -p "$PKG_RES_IN" "$PKG_RES/src" "$PKG_RES/dep/src"
    pe_resource_inputs "$PKG_RES_IN"
    cp "$PKG_RES_IN/app.res" "$PKG_RES/app.res"
    cp "$PKG_RES_IN/tree.res" "$PKG_RES/dep/tree.res"
    cp "$PKG_RES_IN/manifest.res" "$PKG_RES/manifest.res"
    cp "$PKG_RES_IN/ansi.xml" "$PKG_RES/ansi.xml"
    printf '%s\n' '(define (answer) : i64 42)' > "$PKG_RES/dep/src/lib.tl"
    printf '%s\n' '(import dep.src.lib as dep)' '(define (main) : i64 (dep.answer))' > "$PKG_RES/src/app.tl"
    cat > "$PKG_RES/dep/typelisp.pkg" <<'PKG'
(package (name "pe_res_dep") (version "0.1.0") (kind "lib") (entry "src/lib.tl")
  (link (windows-resources "tree.res")))
PKG
    pkg_res_build() {
        label=$1
        manifest_clause=$2
        res_clause=$3
        cat > "$PKG_RES/typelisp.pkg" <<PKG
(package (name "pe_res_app") (version "0.1.0") (kind "bin") (entry "src/app.tl")
  (dependencies (dep "dep"))
  (link $res_clause $manifest_clause))
PKG
        build "pkg-res-$label" --manifest-path "$PKG_RES/typelisp.pkg" --no-prebuilt-stdlib
        llvm-readobj --coff-resources "$PKG_RES/target/dev/pe_res_app.exe" | tr -d '\r' > "$PKG_RES/$label.txt"
    }
    pkg_res_expect_fail() {
        label=$1
        manifest_clause=$2
        res_clause=$3
        needle=$4
        cat > "$PKG_RES/typelisp.pkg" <<PKG
(package (name "pe_res_app") (version "0.1.0") (kind "bin") (entry "src/app.tl")
  (dependencies (dep "dep"))
  (link $res_clause $manifest_clause))
PKG
        if PATH="$ROOT/$RUN/no-tools" TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build \
            --manifest-path "$PKG_RES/typelisp.pkg" --no-prebuilt-stdlib --target windows-x86_64 \
            > "$PKG_RES/$label.log" 2>&1; then
            echo "package resource check $label unexpectedly succeeded" >&2
            exit 1
        fi
        grep -F "$needle" "$PKG_RES/$label.log" >/dev/null || { cat "$PKG_RES/$label.log" >&2; exit 1; }
    }
    # Verify manifest modes & cross-package .res merge.
    pkg_res_build none '(windows-manifest none)' '(windows-resources "app.res")'
    if grep -F 'Type: MANIFEST' "$PKG_RES/none.txt"; then
        echo 'windows-manifest none embedded RT_MANIFEST' >&2
        exit 1
    fi
    grep -F 'Total Number of Resources: 10' "$PKG_RES/none.txt" >/dev/null

    pkg_res_build default '(windows-manifest default)' '(windows-resources "app.res")'
    grep -F 'Type: MANIFEST' "$PKG_RES/default.txt" >/dev/null
    grep -F 'Total Number of Resources: 11' "$PKG_RES/default.txt" >/dev/null

    pkg_res_build file '(windows-manifest (file "ansi.xml"))' '(windows-resources "app.res")'
    grep -F 'Type: MANIFEST' "$PKG_RES/file.txt" >/dev/null
    grep -F 'Total Number of Resources: 11' "$PKG_RES/file.txt" >/dev/null

    # Freshness: unchanged build is fresh; changing manifest file or .res rebuilds.
    PATH="$ROOT/$RUN/no-tools" TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build \
        --manifest-path "$PKG_RES/typelisp.pkg" --no-prebuilt-stdlib --target windows-x86_64 --message-format json > "$PKG_RES/fresh1"
    grep -F '"state":"fresh"' "$PKG_RES/fresh1" >/dev/null || { cat "$PKG_RES/fresh1" >&2; exit 1; }
    printf '<!-- changed -->\r\n' >> "$PKG_RES/ansi.xml"
    PATH="$ROOT/$RUN/no-tools" TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build \
        --manifest-path "$PKG_RES/typelisp.pkg" --no-prebuilt-stdlib --target windows-x86_64 --message-format json > "$PKG_RES/rebuilt-mf"
    grep -F '"state":"rebuilt"' "$PKG_RES/rebuilt-mf" >/dev/null || { cat "$PKG_RES/rebuilt-mf" >&2; exit 1; }
    # Touch .res with valid modified RCDATA payload (flip last byte in padding-safe area? replace with app.res+tree.res copy)
    cp "$PKG_RES/app.res" "$PKG_RES/app.res.orig"
    printf '\0\0\0\0\40\0\0\0\377\377\012\000\377\377\143\000\0\0\0\0\0\0\0\0\011\004\0\0\0\0\0\0' >> "$PKG_RES/app.res"
    PATH="$ROOT/$RUN/no-tools" TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build \
        --manifest-path "$PKG_RES/typelisp.pkg" --no-prebuilt-stdlib --target windows-x86_64 --message-format json > "$PKG_RES/rebuilt-res"
    grep -F '"state":"rebuilt"' "$PKG_RES/rebuilt-res" >/dev/null || { cat "$PKG_RES/rebuilt-res" >&2; exit 1; }
    mv "$PKG_RES/app.res.orig" "$PKG_RES/app.res"

    # Structured manifests: all 3 execution levels, with and without active-code-page utf-8.
    pkg_res_build s-invoker '(windows-manifest (structured (execution-level as-invoker) (active-code-page utf-8)))' '(windows-resources "app.res")'
    cmp "$PKG_RES/default.txt" "$PKG_RES/s-invoker.txt"
    pkg_res_build s-highest '(windows-manifest (structured (active-code-page utf-8) (execution-level highest-available)))' '(windows-resources "app.res")'
    grep -F 'Type: MANIFEST' "$PKG_RES/s-highest.txt" >/dev/null
    pkg_res_build s-admin '(windows-manifest (structured (execution-level require-administrator)))' '(windows-resources "app.res")'
    grep -F 'Type: MANIFEST' "$PKG_RES/s-admin.txt" >/dev/null
    if cmp -s "$PKG_RES/default.txt" "$PKG_RES/s-admin.txt"; then
        echo 'structured require-administrator without active-code-page matched default' >&2
        exit 1
    fi

    # Nested `(windows ...)` scope in `(link ...)` works identically.
    pkg_res_build nested '(windows (windows-manifest default) (windows-resources "app.res"))' ''
    cmp "$PKG_RES/default.txt" "$PKG_RES/nested.txt"

    # Pre-serialization conflicts and diagnostics.
    pkg_res_expect_fail rt-manifest-conflict '(windows-manifest default)' '(windows-resources "app.res" "manifest.res")' 'duplicate resource 24/1/1033'
    pkg_res_expect_fail structured-rt-manifest-conflict '(windows-manifest (structured (execution-level as-invoker)))' '(windows-resources "app.res" "manifest.res")' 'structured manifest'
    cp "$PKG_RES_IN/tree.res" "$PKG_RES/dup-tree.res"
    pkg_res_expect_fail dup-res-leaf '(windows-manifest none)' '(windows-resources "dup-tree.res")' 'duplicate resource "ASM"/5/1033'
    pkg_res_expect_fail missing-res '(windows-manifest none)' '(windows-resources "missing.res")' 'missing.res'
    printf 'not a res file' > "$PKG_RES/bad.res"
    pkg_res_expect_fail invalid-res '(windows-manifest none)' '(windows-resources "bad.res")' 'invalid compiled .res file'
    printf '<!DOCTYPE assembly><assembly/>' > "$PKG_RES/bad.manifest"
    pkg_res_expect_fail invalid-mf '(windows-manifest (file "bad.manifest"))' '' 'document type or entity'
    pkg_res_expect_fail linux-scope '(linux (windows-manifest none))' '' 'only valid for Windows'

    # Dependency with non-default windows-manifest is rejected cleanly.
    cat > "$PKG_RES/dep/typelisp.pkg" <<'PKG'
(package (name "pe_res_dep") (version "0.1.0") (kind "lib") (entry "src/lib.tl")
  (link (windows-manifest none)))
PKG
    pkg_res_expect_fail dep-manifest '(windows-manifest default)' '' 'only the root package may own the application manifest'
    if [ "$windows" = 0 ]; then
        mkdir -p "$PKG_RES"
        cat > "$PKG_RES/dep/typelisp.pkg" <<'PKG'
(package (name "pe_res_dep") (version "0.1.0") (kind "lib") (entry "src/lib.tl")
  (link (windows-resources "tree.res")))
PKG
        cat > "$PKG_RES/typelisp.pkg" <<'PKG'
(package (name "pe_res_app") (version "0.1.0") (kind "bin") (entry "src/app.tl")
  (dependencies (dep "dep"))
  (link (windows-resources "fifo.res") (windows-manifest none)))
PKG
        rm -f "$PKG_RES/fifo.res"
        mkfifo "$PKG_RES/fifo.res"
        cap_status=0
        timeout -k 2 15 env PATH="$ROOT/$RUN/no-tools" \
            TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe \
            "$TL" build --manifest-path "$PKG_RES/typelisp.pkg" --no-prebuilt-stdlib \
            --target windows-x86_64 > "$PKG_RES/fifo-res.log" 2>&1 || cap_status=$?
        test "$cap_status" = 1 || { cat "$PKG_RES/fifo-res.log" >&2; exit 1; }
        grep -F 'fifo.res' "$PKG_RES/fifo-res.log" >/dev/null ||
            { cat "$PKG_RES/fifo-res.log" >&2; exit 1; }
        rm -f "$PKG_RES/fifo.res"
    fi

    # A 1120-byte compiled resource from lib-pe-resources stays fresh until
    # its same-size bytes change, and oversized sparse or cap+1 inputs are
    # rejected before any linker or publication, keeping prior outputs intact.
    PKG_CAP="$RUN/pkg-res-cap"
    mkdir -p "$PKG_CAP/src"
    printf '%s\n' '(define (main) : i64 42)' > "$PKG_CAP/src/app.tl"
    cat > "$PKG_CAP/typelisp.pkg" <<'PKG'
(package (name "pe_res_cap") (version "0.1.0") (kind "bin") (entry "src/app.tl")
  (link (windows-resources "app.res") (windows-manifest none)))
PKG
    pkg_cap_build() {
        label=$1
        shift
        cap_status=0
        env PATH="$ROOT/$RUN/no-tools" \
            TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$@" \
            "$TL" build --manifest-path "$PKG_CAP/typelisp.pkg" \
            --no-prebuilt-stdlib --target windows-x86_64 --message-format json \
            > "$PKG_CAP/$label.json" 2>&1 || cap_status=$?
        return "$cap_status"
    }
    pkg_cap_ok() {
        pkg_cap_build "$1" || { cat "$PKG_CAP/$1.json" >&2; exit 1; }
    }
    pkg_cap_limited_reject() {
        cap_status=0
        pkg_cap_build "$1" "$(command -v bash)" -c \
            'ulimit -v 2097152 && exec "$@"' _ || cap_status=$?
        test "$cap_status" = 1 || { cat "$PKG_CAP/$1.json" >&2; exit 1; }
        grep -F 'build: cannot fingerprint native link input' "$PKG_CAP/$1.json" >/dev/null &&
            grep -F "$PKG_CAP/app.res: resource file exceeds input limit" "$PKG_CAP/$1.json" >/dev/null &&
            ! grep -F '"state":"fresh"' "$PKG_CAP/$1.json" >/dev/null ||
            { cat "$PKG_CAP/$1.json" >&2; exit 1; }
    }
    cp tests/fixtures/pe-resources/app.res.in "$PKG_CAP/app.res"
    [ "$(wc -c < "$PKG_CAP/app.res" | tr -d ' ')" = 1120 ] ||
        { echo 'compiled app.res is not the 1120-byte control' >&2; exit 1; }
    pkg_cap_ok control
    grep -F '"exit_code":0' "$PKG_CAP/control.json" >/dev/null
    pkg_cap_ok control-fresh
    grep -F '"state":"fresh"' "$PKG_CAP/control-fresh.json" >/dev/null
    cp "$PKG_CAP/app.res" "$PKG_CAP/app.res.saved"
    printf '\000' | dd of="$PKG_CAP/app.res" bs=1 seek=549 conv=notrunc 2>/dev/null
    [ "$(wc -c < "$PKG_CAP/app.res" | tr -d ' ')" = 1120 ] ||
        { echo 'same-size edit changed app.res length' >&2; exit 1; }
    pkg_cap_ok control-changed
    grep -F '"state":"rebuilt"' "$PKG_CAP/control-changed.json" >/dev/null
    cp "$PKG_CAP/target/dev/pe_res_cap.exe" "$PKG_CAP/exe.before"
    cp "$PKG_CAP/target/dev/pe_res_cap.exe.runtime-inputs" "$PKG_CAP/inputs.before"
    if [ "$windows" = 0 ]; then
        for spec in 'sparse 5368709120' 'cap+1 536870913'; do
            label=${spec%% *}
            rm -f "$PKG_CAP/app.res"
            truncate -s "${spec##* }" "$PKG_CAP/app.res"
            pkg_cap_limited_reject "$label"
            cmp "$PKG_CAP/exe.before" "$PKG_CAP/target/dev/pe_res_cap.exe"
            cmp "$PKG_CAP/inputs.before" "$PKG_CAP/target/dev/pe_res_cap.exe.runtime-inputs"
        done
        rm -rf "$PKG_CAP/target"
        rm -f "$PKG_CAP/app.res"
        truncate -s 536870913 "$PKG_CAP/app.res"
        pkg_cap_limited_reject cap-clean
        test ! -e "$PKG_CAP/target/dev/pe_res_cap.exe"
        test ! -e "$PKG_CAP/target/dev/pe_res_cap.exe.runtime-inputs"
        rm -f "$PKG_CAP/app.res"

        # The 1120-byte control plus a sparse tail that overshoots the pooled
        # limit by one byte is rejected on the tail before linker events.
        PKG_AGG="$RUN/pkg-res-agg"
        mkdir -p "$PKG_AGG/src"
        printf '%s\n' '(define (main) : i64 42)' > "$PKG_AGG/src/app.tl"
        cat > "$PKG_AGG/typelisp.pkg" <<'PKG'
(package (name "pe_res_agg") (version "0.1.0") (kind "bin") (entry "src/app.tl")
  (link (windows-resources "app.res" "tail.res") (windows-manifest none)))
PKG
        cp tests/fixtures/pe-resources/app.res.in "$PKG_AGG/app.res"
        cp tests/fixtures/pe-resources/tree.res.in "$PKG_AGG/tail.res"
        agg_status=0
        env PATH="$ROOT/$RUN/no-tools" \
            TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe \
            "$TL" build --manifest-path "$PKG_AGG/typelisp.pkg" \
            --no-prebuilt-stdlib --target windows-x86_64 --message-format json \
            > "$PKG_AGG/control.json" 2>&1 || agg_status=$?
        [ "$agg_status" = 0 ] || { cat "$PKG_AGG/control.json" >&2; exit 1; }
        grep -F '"exit_code":0' "$PKG_AGG/control.json" >/dev/null
        cp "$PKG_AGG/target/dev/pe_res_agg.exe" "$PKG_AGG/exe.before"
        cp "$PKG_AGG/target/dev/pe_res_agg.exe.runtime-inputs" "$PKG_AGG/inputs.before"
        pkg_agg_limited_reject() {
            label=$1
            agg_status=0
            env PATH="$ROOT/$RUN/no-tools" \
                TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe \
                "$(command -v bash)" -c 'ulimit -v 2097152 && exec "$@"' _ \
                "$TL" build --manifest-path "$PKG_AGG/typelisp.pkg" \
                --no-prebuilt-stdlib --target windows-x86_64 --message-format json \
                > "$PKG_AGG/$label.json" 2>&1 || agg_status=$?
            test "$agg_status" = 1 || { cat "$PKG_AGG/$label.json" >&2; exit 1; }
            grep -F 'build: cannot fingerprint native link input' "$PKG_AGG/$label.json" >/dev/null &&
                grep -F "$PKG_AGG/tail.res: resource file exceeds input limit" "$PKG_AGG/$label.json" >/dev/null &&
                ! grep -F '"state":"fresh"' "$PKG_AGG/$label.json" >/dev/null &&
                ! grep -F '"kind":"link-plan"' "$PKG_AGG/$label.json" >/dev/null &&
                ! grep -F '"kind":"native-tool"' "$PKG_AGG/$label.json" >/dev/null ||
                { cat "$PKG_AGG/$label.json" >&2; exit 1; }
        }
        rm -f "$PKG_AGG/tail.res"
        truncate -s 536869793 "$PKG_AGG/tail.res"
        pkg_agg_limited_reject cap+1
        cmp "$PKG_AGG/exe.before" "$PKG_AGG/target/dev/pe_res_agg.exe"
        cmp "$PKG_AGG/inputs.before" "$PKG_AGG/target/dev/pe_res_agg.exe.runtime-inputs"
        rm -rf "$PKG_AGG/target"
        pkg_agg_limited_reject cap-clean
        test ! -e "$PKG_AGG/target/dev/pe_res_agg.exe"
        test ! -e "$PKG_AGG/target/dev/pe_res_agg.exe.runtime-inputs"
        rm -f "$PKG_AGG/tail.res"
    fi
    mv "$PKG_CAP/app.res.saved" "$PKG_CAP/app.res"
}

# Bounded PE input checks: missing/malformed paths, sparse over-limit
# rejection before allocation, and nonregular operands without hanging.
check_input_caps() {
    CAP="$RUN/cap"
    TLS="$RUN/tls"
    mkdir -p "$CAP"
    truncate -s 5G "$CAP/cap-sparse.obj"
    truncate -s 5G "$CAP/cap-sparse.lib"
    truncate -s 5G "$CAP/cap-sparse.res"
    truncate -s 5G "$CAP/cap-sparse.pdb"
    cap_status=0
    bash -c 'ulimit -v 4194304 && exec "$@"' _ "$RUN/oracle.exe" \
        "$CAP/cap-sparse.obj" "$CAP/cap-out.exe" > "$CAP/cap-obj.log" 2>&1 || cap_status=$?
    test "$cap_status" = 1
    grep -F 'COFF object exceeds input limit' "$CAP/cap-obj.log" >/dev/null
    test ! -e "$CAP/cap-out.exe"
    cap_status=0
    bash -c 'ulimit -v 4194304 && exec "$@"' _ "$RUN/oracle.exe" \
        "$TLS/tls.obj" "$CAP/cap-out.exe" "$CAP/cap-sparse.lib" > "$CAP/cap-lib.log" 2>&1 || cap_status=$?
    test "$cap_status" = 1
    grep -F 'COFF archive exceeds input limit' "$CAP/cap-lib.log" >/dev/null
    test ! -e "$CAP/cap-out.exe"
    cap_status=0
    bash -c 'ulimit -v 4194304 && exec "$@"' _ "$RUN/oracle.exe" \
        "$TLS/tls.obj" "$CAP/cap-out.exe" "$CAP/cap-sparse.res" > "$CAP/cap-res.log" 2>&1 || cap_status=$?
    test "$cap_status" = 1
    grep -F 'COFF archive exceeds input limit' "$CAP/cap-res.log" >/dev/null
    test ! -e "$CAP/cap-out.exe"
    cap_status=0
    bash -c 'ulimit -v 4194304 && exec "$@"' _ "$RUN/oracle.exe" --check-pair \
        "$TLS/tls.exe" "$CAP/cap-sparse.pdb" > "$CAP/cap-pair.log" 2>&1 || cap_status=$?
    test "$cap_status" = 1
    grep -F 'pair exceeds size limits' "$CAP/cap-pair.log" >/dev/null
    cap_status=0
    "$RUN/oracle.exe" "$CAP/cap-missing.obj" "$CAP/cap-missing-out.exe" \
        > "$CAP/cap-missing.log" 2>&1 || cap_status=$?
    test "$cap_status" = 1
    grep -F 'cap-missing.obj' "$CAP/cap-missing.log" >/dev/null
    test ! -e "$CAP/cap-missing-out.exe"
    printf 'not an archive' > "$CAP/cap-bad.lib"
    cap_status=0
    "$RUN/oracle.exe" "$TLS/tls.obj" "$CAP/cap-bad-out.exe" "$CAP/cap-bad.lib" \
        > "$CAP/cap-bad.log" 2>&1 || cap_status=$?
    test "$cap_status" = 1
    grep -F 'cap-bad.lib' "$CAP/cap-bad.log" >/dev/null
    test ! -e "$CAP/cap-bad-out.exe"
    mkfifo "$CAP/cap-fifo.obj" "$CAP/cap-fifo.lib" "$CAP/cap-fifo.res" "$CAP/cap-fifo.pdb"
    for kind in obj lib res; do
        cap_status=0
        case "$kind" in
            obj) timeout -k 2 15 "$RUN/oracle.exe" "$CAP/cap-fifo.obj" \
                "$CAP/cap-fifo-out.exe" > "$CAP/cap-fifo-$kind.log" 2>&1 || cap_status=$? ;;
            *) timeout -k 2 15 "$RUN/oracle.exe" "$TLS/tls.obj" \
                "$CAP/cap-fifo-out.exe" "$CAP/cap-fifo.$kind" \
                > "$CAP/cap-fifo-$kind.log" 2>&1 || cap_status=$? ;;
        esac
        test "$cap_status" = 1 || { cat "$CAP/cap-fifo-$kind.log" >&2; exit 1; }
        grep -F "cap-fifo.$kind" "$CAP/cap-fifo-$kind.log" >/dev/null
        test ! -e "$CAP/cap-fifo-out.exe"
    done
    cap_status=0
    timeout -k 2 15 "$RUN/oracle.exe" --check-pair "$TLS/tls.exe" "$CAP/cap-fifo.pdb" \
        > "$CAP/cap-fifo-pair.log" 2>&1 || cap_status=$?
    test "$cap_status" = 1 || { cat "$CAP/cap-fifo-pair.log" >&2; exit 1; }
    grep -F 'cap-fifo.pdb' "$CAP/cap-fifo-pair.log" >/dev/null
    rm -f "$CAP/cap-sparse.obj" "$CAP/cap-sparse.lib" "$CAP/cap-sparse.res" "$CAP/cap-sparse.pdb"
}

# Discarded CodeView relocations cannot pull in another definition. A live
# reference into that metadata or a corrupt debug section extent must fail.
check_codeview_discard() {
PD="$RUN/pdata"
DC="$RUN/pdata-discard"
mkdir -p "$DC"
cp "$PD/reverse.s" "$DC/codeview.s"
cat >> "$DC/codeview.s" <<'ASM'
.section .debug$S,"dr"
cv_info:
    .long 4
    .secrel32 debug_only_symbol
ASM
clang --target=x86_64-pc-windows-msvc -c "$DC/codeview.s" -o "$DC/codeview.obj"
"$RUN/oracle.exe" "$DC/codeview.obj" "$DC/codeview.exe"
cmp "$PD/sorted.exe" "$DC/codeview.exe"

# The first spelling of the short name is in the COFF section header.
header=$(LC_ALL=C grep -aobF '.debug$S' "$DC/codeview.obj" | head -1 | cut -d: -f1)
test -n "$header"
cp "$DC/codeview.obj" "$DC/bad-debug.obj"
printf '\377\377\377\377' | dd of="$DC/bad-debug.obj" bs=1 seek=$((header + 20)) conv=notrunc 2>/dev/null
if "$RUN/oracle.exe" "$DC/bad-debug.obj" "$DC/codeview.exe" 2>"$DC/bad-debug.log"; then exit 1; fi
grep -F 'unsupported COFF section or invalid extent' "$DC/bad-debug.log" >/dev/null

printf '%s\n' '.data' '.quad cv_info' >> "$DC/codeview.s"
clang --target=x86_64-pc-windows-msvc -c "$DC/codeview.s" -o "$DC/live-debug.obj"
if "$RUN/oracle.exe" "$DC/live-debug.obj" "$DC/codeview.exe" 2>"$DC/live-debug.log"; then exit 1; fi
grep -F 'reference to discarded COFF section' "$DC/live-debug.log" >/dev/null

# ADDR32 cannot encode a process VA above 4 GiB. Preserve the destination
# when an otherwise valid input fails its checked relocation.
cp "$RUN/main.exe" "$DC/preserved.exe"
cp "$PD/reverse.s" "$DC/overflow.s"
printf '%s\n' '.data' '.long _tl_start' >> "$DC/overflow.s"
clang --target=x86_64-pc-windows-msvc -c "$DC/overflow.s" -o "$DC/overflow.obj"
if "$RUN/oracle.exe" "$DC/overflow.obj" "$DC/preserved.exe" 2>"$DC/overflow.log"; then exit 1; fi
grep -F 'AMD64 relocation overflow' "$DC/overflow.log" >/dev/null
cmp "$RUN/main.exe" "$DC/preserved.exe"
}

# The resolver's file and socket checks must link through the kernel32 profile.
check_resolver() {
RV="$RUN/resolver"
mkdir -p "$RV"
cat > "$RV/resolver-handles.tl" <<'SRC'
(unsafe
  (extern (open-file
    [name : (Ptr u16)] [access : u32] [share : u32] [security : i64]
    [disposition : u32] [attributes : u32] [template : i64]) : i64 (:symbol "CreateFileW")))
(unsafe
  (extern (file-type [handle : i64]) : u32 (:symbol "GetFileType")))
(unsafe
  (extern (handle-information [handle : i64] [flags : (MutPtr u32)]) : i32 (:symbol "GetHandleInformation")))
(unsafe
  (extern (close-handle [handle : i64]) : i32 (:symbol "CloseHandle")))

(define (main) : i64
  (let
    [nul : (Array u16 4) (array (cast 78 : u16) (cast 85 : u16) (cast 76 : u16) (cast 0 : u16))]
    [flags : u32 0]
    (unsafe
      (let
        [handle : i64 (open-file (ptr-cast (ptr-addr-of nul) : (Ptr u16)) 0 3 0 3 0 0)]
        (when (= handle -1) (return 1))
        (let
          [kind : u32 (file-type handle)]
          [checked : i32 (handle-information handle (ptr-addr-of flags))]
          [closed : i32 (close-handle handle)]
          (if (and (= kind 2) (!= checked 0) (!= closed 0)) 42 1))))))
SRC
build resolver-handles "$RV/resolver-handles.tl" --no-prebuilt-stdlib -o "$RV/resolver-handles.exe"
llvm-readobj --coff-imports "$RV/resolver-handles.exe" > "$RV/resolver-handles.imports"
for symbol in CreateFileW GetFileType GetHandleInformation; do
    awk -v symbol="$symbol" '
        $1 == "Name:" { dll = tolower($2); sub(/\r$/, "", dll) }
        $1 == "Symbol:" && $2 == symbol && dll == "kernel32.dll" { found = 1 }
        END { exit !found }
    ' "$RV/resolver-handles.imports" || { echo "Missing kernel32 import $symbol" >&2; exit 1; }
done
execute "$RV/resolver-handles.exe"

# Exercise each unsupported neighbor separately so an earlier unresolved
# symbol cannot hide a new static import. Once internal PE linking is selected
# (#7424), unresolved symbols fail closed directly in typelisp-static-pe-v1
# with zero host fallback.
for symbol in GetSystemDirectoryA GetFileSize GetFileTypeEx ReadFileEx GetAdaptersAddresses; do
    cat > "$RV/neighbor.tl" <<SRC
(unsafe (extern (neighbor) : i64 (:symbol "$symbol")))
(define (main) : i64 (unsafe (neighbor)))
SRC
    if PATH="$ROOT/$RUN/no-tools" TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build \
        "$RV/neighbor.tl" --target windows-x86_64 --no-prebuilt-stdlib --message-format json \
        -o "$RV/neighbor.exe" > "$RV/neighbor.events" 2>&1; then
        echo "Unexpected built-in resolver import: $symbol" >&2
        exit 1
    fi
    grep -F "unresolved external: $symbol" "$RV/neighbor.events" >/dev/null &&
        grep -F '"tool":"typelisp-static-pe-v1","exit_code":1' "$RV/neighbor.events" >/dev/null ||
        { cat "$RV/neighbor.events" >&2; exit 1; }
    test ! -e "$RV/neighbor.exe"
done

# A failed public link must preserve the last published bytes and never fall
# back to a host linker.
cp "$RUN/main.exe" "$RV/main.exe"
cat > "$RV/missing.tl" <<'SRC'
(unsafe (extern (missing-native) : i64 (:symbol "intentionally_missing_pe_symbol")))
(define (main) : i64 (unsafe (missing-native)))
SRC
if TYPELISP_WINDOWS_LINK=__typelisp_denied_linker__.exe "$TL" build "$RV/missing.tl" --target windows-x86_64 \
    --no-prebuilt-stdlib --message-format json -o "$RV/main.exe" > "$RV/failure" 2>&1; then exit 1; fi
grep -F 'unresolved external: intentionally_missing_pe_symbol' "$RV/failure" >/dev/null
grep -F '"tool":"typelisp-static-pe-v1","exit_code":1' "$RV/failure" >/dev/null
cmp "$RUN/main.exe" "$RV/main.exe"
}

POOL_JOBS=${TYPELISP_WINDOWS_LINK_JOBS:-}
if [ -z "$POOL_JOBS" ]; then
    if [ "${BOOTSTRAP_JOBS:-}" = 1 ]; then
        POOL_JOBS=1
    else
        POOL_JOBS=4
    fi
fi

bounded_pool_run_job() {
    (
        case "$1" in
            main | again) build "$1" tests/integration/hello.tl --no-prebuilt-stdlib -o "$RUN/$1.exe" ;;
            package) check_package ;;
            stdin) check_stdin ;;
            debug-a | debug-b) check_debug "$1" ;;
            debug-o2) check_debug "$1" --opt-level 2 ;;
            debug-package)
                write_package "$RUN/pkgd"
                build "$1" --manifest-path "$RUN/pkgd/typelisp.pkg" --no-prebuilt-stdlib --release --debug
                ;;
            sysroot) scripts/build-stdlib-sysroot.sh "$TL" "$sysroot" --target windows-x86_64 ;;
            hydrated) check_hydrated ;;
            sysroot-arena) check_sysroot_arena ;;
            generations) check_generations ;;
            oracle)
                "$TL" build tools/pe-static-oracle/main.tl --no-prebuilt-stdlib \
                    --stdlib-root stdlib --stdlib-root src -o "$RUN/oracle.exe"
                ;;
            resource-pair) check_resource_pair ;;
            debug-verify) check_debug_verify ;;
            process) check_process ;;
            tls) check_tls ;;
            input-caps) check_input_caps ;;
            codeview) check_codeview ;;
            z7) scripts/verify-pe-z7-debug.sh "$TL" "$ROOT/$RUN" "$archive_prefix" ;;
            coff-policy) scripts/verify-coff-resolution-policy.sh "$ROOT/$RUN" ;;
            coff-checks)
                check_imports
                check_replace
                check_pdata
                check_codeview_discard
                ;;
            unwind) check_unwind ;;
            order) check_order ;;
            resources) check_resources ;;
            pkg-resources) check_package_windows_resources ;;
            resolver) check_resolver ;;
        esac
    ) > "$RUN/$1.log" 2>&1
}

PE_QUEUE="$RUN/queue"
: > "$PE_QUEUE"
[ "$windows" = 0 ] || printf '%s\n' 'generations|4096' >> "$PE_QUEUE"
if [ "$build_sysroot" = 1 ]; then
    printf '%s\n' 'sysroot|2048' 'hydrated|512|sysroot' 'sysroot-arena|512|sysroot' >> "$PE_QUEUE"
elif [ -n "$sysroot" ]; then
    printf '%s\n' 'hydrated|512' 'sysroot-arena|512' >> "$PE_QUEUE"
fi
printf '%s\n' \
    'oracle|1024' \
    'codeview|1024|oracle' \
    'coff-policy|512|oracle' \
    'z7|512|oracle' \
    'pkg-resources|512' \
    'order|512' \
    'resource-pair|512' \
    'main|256' \
    'again|256' \
    'debug-a|256' \
    'debug-b|256' \
    'debug-o2|256' \
    'debug-package|512' \
    'debug-verify|512|oracle,main,again,debug-a,debug-b,debug-o2,debug-package' \
    'tls|512|oracle' \
    'resources|256|oracle' \
    'unwind|256|oracle' \
    'coff-checks|256|oracle,main' \
    'resolver|256|main' \
    'package|512' \
    'stdin|256' \
    'process|256' >> "$PE_QUEUE"
[ "$windows" = 1 ] || printf '%s\n' 'input-caps|256|oracle,tls' >> "$PE_QUEUE"
bounded_pool_init "$RUN/pool" 6144 "$PE_QUEUE"
bounded_pool_start "$RUN/pool" "$POOL_JOBS"
pool_status=0
bounded_pool_join "$RUN/pool" || pool_status=$?
while IFS='|' read -r job rest; do
    [ ! -f "$RUN/$job.log" ] || cat "$RUN/$job.log"
    [ ! -f "$RUN/pool/results/$job" ] || [ "$(cat "$RUN/pool/results/$job")" = 0 ] ||
        echo "[static-pe] $job failed" >&2
done < "$PE_QUEUE"
[ "$pool_status" = 0 ] || exit "$pool_status"

# The second generation must retain a working public build command.
if [ "$windows" = 1 ]; then
    TL="$ROOT/$RUN/gen2.exe"
    build from-gen2 "$RUN/hydrated.tl" --sysroot "$sysroot" -o "$RUN/from-gen2.exe"
    execute "$RUN/from-gen2.exe"
fi
echo 'Static PE build, archive selection, import, unwind, TLS and publication checks passed.'
