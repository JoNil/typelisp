#!/bin/sh
# Exercise the public route with every native tool denied. Use GNU binutils
# separately to compare execution and inspect the published files.
set -eu
ROOT=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
TL=${TYPELISP_BIN:?compiler required}
case "$TL" in */*) ;; *) TL=$(command -v "$TL");; esac
case "$TL" in /*) ;; *) TL="$ROOT/$TL";; esac
WORK="$ROOT/target/exp/static-elf-link"
mkdir -p "$WORK"
RUN=$(mktemp -d "$WORK/run.XXXXXXXX")
trap 'rm -rf "$RUN"' EXIT
mkdir "$RUN/deny"
for tool in ld ld.bfd ld.gold ld.lld lld as ar cc gcc clang configured-cc; do
    cat > "$RUN/deny/$tool" <<'DENY'
#!/bin/sh
echo "$0" >> "$ELF_DENIED"
exit 99
DENY
    chmod +x "$RUN/deny/$tool"
done
export ELF_DENIED="$RUN/unexpected"
denied() { TYPELISP_LINUX_CC="$RUN/deny/configured-cc" PATH="$RUN/deny:$PATH" "$@"; }
capture() {
    prefix=$1
    shift
    status=0
    "$@" >"$prefix.out" 2>"$prefix.err" || status=$?
    echo "$status" >"$prefix.status"
}

llvm_strip=$(command -v llvm-strip || command -v llvm-strip-18) ||
    { echo 'llvm-strip is required' >&2; exit 1; }

# The loads are congruent modulo their page alignment, never writable and
# executable, share no virtual page and are packed in the file: each one that
# has file bytes starts at the next multiple of `gap`, by default the -Os
# alignment of 128. Other levels align to a page.
packed_loads() {
    readelf -Wl "$1" |
        awk '$1 == "LOAD" {f = ""; for (i = 7; i < NF; i++) f = f $i; print $2, $3, $5, $6, f, $NF}' | (
        gap=${2:-128}
        loads=0 end=0 last_page=-1
        while read -r offset address filesz memsz flags align; do
            test "$align" = 0x1000
            test "$((offset % 4096))" = "$((address % 4096))"
            case $flags in *W*E*) exit 1 ;; esac
            test "$((address / 4096))" -gt "$last_page"
            # A load without file bytes has any congruent offset (GNU strip
            # rewrites it); the others are packed in order.
            if test "$((filesz))" -gt 0; then
                test "$((offset - end))" -ge 0
                test "$((offset - end))" -lt "$gap"
                test "$((offset % gap))" = 0
                end=$((offset + filesz))
            fi
            last_page=$(((address + memsz - 1) / 4096))
            loads=$((loads + 1))
        done
        test "$loads" = 3
    )
}

# GNU strip and llvm-strip keep the loads packed and the image valid.
# `$1.stripped` and `$1.llvm-stripped` are left for the caller to run.
stripped_images() {
    strip -o "$1.stripped" "$1"
    "$llvm_strip" -o "$1.llvm-stripped" "$1"
    for image in "$1" "$1.stripped" "$1.llvm-stripped"; do
        "$RUN/driver" --validate-image "$image"
        packed_loads "$image" "${2:-128}"
    done
}

note_descriptor() {
    set -- $(readelf -Wl "$1" | awk '$1 == "NOTE" {print $2, $5, $6, $7, $NF}')
    test "$#" = 5 && test "$(($2))" = 48 && test "$(($3))" = 48 &&
        test "$4" = R && test "$(($5))" = 4 || return 1
    printf '%s\n' "$(($1 + 16))"
}

zero_descriptor() {
    head -c "$2" "$1"
    dd if=/dev/zero bs=32 count=1 status=none
    tail -c "+$(($2 + 33))" "$1"
}

u64le() (
    value=$1
    for byte in 1 2 3 4 5 6 7 8; do
        printf '%b' "\\0$(printf '%03o' "$((value % 256))")"
        value=$((value / 256))
    done
)

frame_file() {
    u64le "$(wc -c < "$1")"
    cat "$1"
}

semantic_transcript() {
    u64le 21
    printf '%s' typelisp-elf-build-id
    u64le 1
    frame_file "$2"
    frame_file "$3"
    u64le "$(wc -c < "$1")"
    zero_descriptor "$1" "$descriptor"
}

fast_id() {
    semantic_transcript "$@" > "$RUN/transcript"
    "$RUN/build-id-reference" "$RUN/transcript"
}

verify_note() {
    section=$(readelf -WS "$1" | awk '
        /[.]note[.]gnu[.]build-id/ {
            sub(/^.*[.]note[.]gnu[.]build-id +/, "")
            if ($1 != "NOTE" || $6 != "A" || $9 != 4) exit 1
            print $3, $4
            count++
        }
        END { if (count != 1) exit 1 }
    ')
    test "$(printf '%s\n' "$section" | wc -l)" = 1
    if test "${4:-}" = rel; then
        readelf -Wl "$1" | grep -Fq 'There are no program headers'
        descriptor=$((0x${section% *} + 16))
    else
        descriptor=$(note_descriptor "$1")
    fi
    test "$((0x${section% *}))" = "$((descriptor - 16))"
    test "$((0x${section#* }))" = 48
    expected=$(fast_id "$@")
    test "$expected" = "$(readelf -n "$1" | awk '/Build ID:/ {print $NF}')"
    if command -v llvm-readelf >/dev/null 2>&1; then
        test "$expected" = "$(llvm-readelf --notes "$1" | awk '/Build ID:/ {print $NF}')"
    fi
}

"$TL" build tools/elf-static-oracle/build_id_reference.tl --stdlib-root stdlib -o "$RUN/build-id-reference"
"$TL" build tools/elf-static-oracle/main.tl --stdlib-root tools/linker-bench --stdlib-root src --stdlib-root stdlib -o "$RUN/driver"
if ! command -v llvm-readelf >/dev/null 2>&1; then
    echo 'LLVM note reader unavailable; GNU and independent build ID oracles still run.'
fi
mkdir "$RUN/id-fixtures"
"$RUN/driver" --build-id-fixtures "$RUN/id-fixtures"
printf 'ABC' > "$RUN/fixture.manifest"
printf 'DE' > "$RUN/fixture.profile"
for row in '1 REL rel' '2 EXEC exec' '3 DYN dyn'; do
    set -- $row
    stem="$RUN/id-fixtures/$1"
    readelf -h "$stem.sealed" | grep -Eq "Type: +$2 "
    verify_note "$stem.sealed" "$RUN/fixture.manifest" "$RUN/fixture.profile" "$3"
    zero_descriptor "$stem.sealed" "$descriptor" > "$stem.normalized"
    cmp "$stem.zero" "$stem.normalized"
done
"$RUN/driver" --compiler-frames '' "$RUN/direct.manifest" "$RUN/direct.profile"
"$RUN/driver" --mutate-semantic-frames "$RUN/direct.manifest" "$RUN/direct.profile"

cat > "$RUN/argv.tl" <<'TL'
(import stdlib.io)
(define (main) : i64
  (io.print "argument {}\n" (io.arg 1))
  37)
TL
# Compiling the oracle input without the prebuilt stdlib puts the complete
# runtime in this single object. Force the same semantics on both routes.
for source in "$RUN/argv.tl" tests/integration/runtime_panic_site_trap.tl tests/integration/sync_mutex_thread_runtime.tl; do
    name=$(basename "$source" .tl)
    binary="$RUN/$name.bin"
    denied "$TL" build --no-prebuilt-stdlib --stdlib-root stdlib "$source" -o "$binary"
    "$TL" compile "$source" --no-prebuilt-stdlib --stdlib-root stdlib -o "$RUN/main.s"
    "$TL" assemble "$RUN/main.s" -o "$RUN/main.o"
    ld -static -e _tl_start --gc-sections -z start-stop-gc "$RUN/main.o" -o "$RUN/reference"
    capture "$RUN/a" "$binary" hello
    capture "$RUN/b" "$RUN/reference" hello
    for field in out err status; do cmp "$RUN/a.$field" "$RUN/b.$field"; done
    case $name in
      argv) test "$(cat "$RUN/a.status")" = 37; test "$(cat "$RUN/a.out")" = "argument hello";;
      runtime_panic_site_trap) test "$(cat "$RUN/a.status")" = 134;;
      sync_mutex_thread_runtime) test "$(cat "$RUN/a.status")" = 42;;
    esac
    readelf -Wl "$binary" > "$RUN/layout"
    grep -Eq 'LOAD .* R E ' "$RUN/layout"
    grep -Eq 'LOAD .* RW ' "$RUN/layout"
    grep -Eq 'GNU_STACK .* RW ' "$RUN/layout"
    grep -q ' TLS ' "$RUN/layout"
    if grep -Eq 'RWE|INTERP|DYNAMIC' "$RUN/layout"; then exit 1; fi
    # The default level pads each load to a file page.
    stripped_images "$binary" 4096
    for image in "$binary.stripped" "$binary.llvm-stripped"; do
        capture "$RUN/s" "$image" hello
        for field in out err status; do cmp "$RUN/a.$field" "$RUN/s.$field"; done
    done
    entry=$(readelf -h "$binary" | awk '/Entry point/ {print $NF}')
    start=$(nm "$binary" | awk '$3 == "_tl_start" {print "0x"$1}')
    test "$((entry))" = "$((start))"
    verify_note "$binary" "$RUN/direct.manifest" "$RUN/direct.profile"
    "$RUN/driver" --verify-semantic "$binary" "$RUN/direct.manifest" "$RUN/direct.profile"
done
# Missing debug information is a typed admission failure before publication.
cp "$RUN/argv.bin" "$RUN/previous"
capture "$RUN/missing-cu" "$RUN/driver" --compiler-debug-link "$RUN/main.o" '' "$RUN/previous"
test "$(cat "$RUN/missing-cu.status")" = 1
grep -Fq 'DwarfDebug requires a compiler DWARF compilation unit' "$RUN/missing-cu.err"
cmp "$RUN/previous" "$RUN/argv.bin"
readelf -n "$RUN/main.o" > "$RUN/direct-object.notes"
if grep -Fq 'Build ID:' "$RUN/direct-object.notes"; then exit 1; fi
TYPELISP_SYSROOT=none capture "$RUN/run" denied "$TL" run "$RUN/argv.tl" --stdlib-root stdlib -- hello
test "$(cat "$RUN/run.status")" = 37
test "$(cat "$RUN/run.out")" = 'argument hello'
# Exercise the ordinary, hydrated single-stdlib archive row as shipped. The
# bootstrap installs the compiler's sysroot beside it; a bare compiler builds
# its own.
sysroot=${TL%/*}
if [ ! -s "$sysroot/lib/x86_64-unknown-linux-gnu/stdlib.tli" ] ||
    [ ! -s "$sysroot/lib/x86_64-unknown-linux-gnu/libstdlib.a" ]; then
    sysroot="$RUN/sysroot"
    scripts/build-stdlib-sysroot.sh "$TL" "$sysroot" --target linux-x86_64
fi
# Inspect the generated ELF objects with readelf, including members whose
# names use the GNU archive's long-name table.
mkdir "$RUN/archive-objects"
(cd "$RUN/archive-objects" && ar x "$sysroot/lib/x86_64-unknown-linux-gnu/libstdlib.a")
readelf -n "$RUN"/archive-objects/*.o > "$RUN/archive.notes"
if grep -Fq 'Build ID:' "$RUN/archive.notes"; then exit 1; fi
TYPELISP_SYSROOT="$sysroot" denied "$TL" build "$RUN/argv.tl" -o "$RUN/hydrated"
"$RUN/driver" --compiler-frames \
    "$sysroot/lib/x86_64-unknown-linux-gnu/libstdlib.a" \
    "$RUN/hydrated.manifest" "$RUN/hydrated.profile"
verify_note "$RUN/hydrated" "$RUN/hydrated.manifest" "$RUN/hydrated.profile"
"$RUN/driver" --verify-semantic "$RUN/hydrated" "$RUN/hydrated.manifest" "$RUN/hydrated.profile"
cmp "$RUN/direct.profile" "$RUN/hydrated.profile"
capture "$RUN/rejected" "$RUN/driver" --verify-semantic \
    "$RUN/hydrated" "$RUN/direct.manifest" "$RUN/direct.profile"
test "$(cat "$RUN/rejected.status")" = 1
grep -Fq 'GNU build ID digest mismatch' "$RUN/rejected.err"
capture "$RUN/h" "$RUN/hydrated" hello
test "$(cat "$RUN/h.status")" = 37
test "$(cat "$RUN/h.out")" = 'argument hello'

# The member holds the allocator's finished code: an -O2 `tl_region_reset` walks
# from the arena to its segment in one register.
runtime="$RUN/archive-objects/tl_runtime.o"
nm -u "$runtime" | grep -q ' U tl_oom_abort$'
objdump -d --disassemble=tl_region_reset "$runtime" | grep -Fq '0x38(%rax),%rax'
objdump -d --disassemble=tl_alloc_zeroed "$runtime" | grep -Eq 'movups[[:space:]]+%xmm[0-9]+,0x10\(%rax\)'
objdump -d --disassemble=tl_mem_copy8_fwd "$runtime" | grep -Fq 'rep movsq'
cat > "$RUN/member.tl" <<'TL'
(import stdlib.io)
(defstruct Pair (x i64) (y i64))
(define (make [n : i64]) (:cold) : (Box Pair)
  (box (Pair n 5)))
(define (pick [n : i64]) (:cold) : i64
  (let [values : (Array i64 2) (array 0 37)] (array-ref values n)))
(define (main) : i64
  (let [p (make (pick (io.arg-count)))]
    (+ (deref p).x (deref p).y)))
TL
(
    export TYPELISP_SYSROOT="$sysroot"
    . "$ROOT/scripts/lib-native-link.sh"
    archive="$sysroot/lib/x86_64-unknown-linux-gnu/libstdlib.a"
    # Flip the provider twice on the same backend state. Even an entry
    # without a single stdlib call needs the runtime member.
    echo '(define (main) : i64 42)' > "$RUN/empty.tl"
    printf '%s|%s\n' "$RUN/empty.tl" "$RUN/empty.s" \
        "$ROOT/tests/integration/arena_sanitizer.tl" "$RUN/variant.s" \
        "$RUN/member.tl" "$RUN/member.s" > "$RUN/batch"
    "$TL" compile --batch "$RUN/batch" --opt-level 1
    grep -q '^\.extern tl_oom_abort$' "$RUN/empty.s"
    test "$(linux_stdlib_archive_for_asm "$RUN/empty.s" "$TL")" = "$archive"
    test "$(native_link_find_stdlib_archive "$RUN/empty.s")" = "$archive"
    # Internal build uses MIR. The external route consumes textual assembly.
    denied "$TL" build "$RUN/member.tl" --opt-level 1 -o "$RUN/internal"
    grep -Fq 'call tl_alloc16' "$RUN/member.s"
    if grep -q '^tl_thread_init:' "$RUN/member.s"; then exit 1; fi
    as "$RUN/member.s" -o "$RUN/member.o"
    link_native_object member "$RUN/member.o" "$RUN/external" _tl_start "$archive"
    for route in internal external; do
        nm "$RUN/$route" | awk '$3 == "tl_alloc16" {n++} $3 == "tl_alloc64" {exit 1} END {if (n != 1) exit 1}'
        capture "$RUN/ok" "$RUN/$route"
        test "$(cat "$RUN/ok.status")" = 42
        capture "$RUN/bounds" "$RUN/$route" bad
        test "$(cat "$RUN/bounds.status")" = 134
        grep -Fq 'member.tl:6:64: array index out of bounds: index=2 length=2' "$RUN/bounds.err"
    done
    # The allocator call in maybe_result now lives inside the linked function.
    denied "$TL" build tests/integration/maybe_result.tl -o "$RUN/maybe"
    objdump -d --disassemble=_tl_stdlib_string_stdlib_string_append "$RUN/maybe" | grep -Eq 'call.*<tl_alloc>'
    capture "$RUN/result" "$RUN/maybe"
    test "$(cat "$RUN/result.status")" = 65
    # A hydrated variant keeps the inline allocator and needs the stdlib's
    # OOM handler, as does a published seed. A source build defines its own.
    grep -q '^tl_arena_sanitize_enable:' "$RUN/variant.s"
    grep -q '^tl_thread_init:' "$RUN/variant.s"
    test "$(native_link_find_stdlib_archive "$RUN/variant.s")" = "$archive"
    denied "$TL" build tests/integration/arena_sanitizer.tl --opt-level 1 -o "$RUN/variant"
    capture "$RUN/sanitizer" "$RUN/variant" 4
    test "$(cat "$RUN/sanitizer.status")" = 42
    test -z "$(native_link_find_stdlib_archive "$RUN/main.s")"
    test -z "$(TYPELISP_SYSROOT=none native_link_find_stdlib_archive "$RUN/member.s")"
    test "$(TYPELISP_NATIVE_LINK_STDLIB_ARCHIVE="$archive" native_link_find_stdlib_archive "$RUN/main.s")" = "$archive"
)
denied "$TL" build --no-prebuilt-stdlib --stdlib-root stdlib "$RUN/argv.tl" -o "$RUN/repeat"
cmp "$RUN/argv.bin" "$RUN/repeat"
mkdir "$RUN/other-root"
cp "$RUN/argv.tl" "$RUN/other-root/argv.tl"
(cd "$RUN/other-root"; denied "$TL" build --no-prebuilt-stdlib --stdlib-root "$ROOT/stdlib" argv.tl -o relocated)
cmp "$RUN/argv.bin" "$RUN/other-root/relocated"
test ! -e "$ELF_DENIED"

# No ld executable exists on the captured package tool PATH.
mkdir -p "$RUN/no-ld" "$RUN/pkg/src"
ln -s "$(command -v git)" "$RUN/no-ld/git"
cat > "$RUN/pkg/typelisp.pkg" <<'PKG'
(package (name "closed") (version "0.1.0") (kind bin))
PKG
printf '(define (main) : i64 42)\n' > "$RUN/pkg/src/main.tl"
for state in Built Fresh; do
    TYPELISP_SYSROOT=none PATH="$RUN/no-ld" "$TL" build --manifest-path "$RUN/pkg/typelisp.pkg" > "$RUN/pkg.log"
    grep -F "$state $RUN/pkg/target/dev/closed" "$RUN/pkg.log"
done
grep -Fxq "typelisp-package-runtime-inputs-v5" "$RUN/pkg/target/dev/closed.runtime-inputs"
grep -Fxq "link-route 22:typelisp-static-elf-v1" "$RUN/pkg/target/dev/closed.runtime-inputs"
grep -Fq "link-manifest-sha256 64:" "$RUN/pkg/target/dev/closed.runtime-inputs"
capture "$RUN/pkg-run" "$RUN/pkg/target/dev/closed"
test "$(cat "$RUN/pkg-run.status")" = 42
verify_note "$RUN/pkg/target/dev/closed" "$RUN/direct.manifest" "$RUN/direct.profile"

# The public debug policy is in both canonical frames and the package cache.
"$RUN/driver" --compiler-debug-frames '' "$RUN/debug.manifest" "$RUN/debug.profile"
for frame in manifest profile; do
    if cmp -s "$RUN/direct.$frame" "$RUN/debug.$frame"; then exit 1; fi
done
mkdir "$RUN/source-a" "$RUN/source-b"
for root in source-a source-b; do
    cp "$RUN/argv.tl" "$RUN/$root/argv.tl"
    TYPELISP_REMAP_PATH_PREFIX="$RUN/$root=/src" denied "$TL" build "$RUN/$root/argv.tl" \
        --debug --opt-level 0 --no-prebuilt-stdlib --stdlib-root stdlib -o "$RUN/$root/argv"
done
cmp "$RUN/source-a/argv" "$RUN/source-b/argv"
verify_note "$RUN/source-a/argv" "$RUN/debug.manifest" "$RUN/debug.profile"
"$RUN/driver" --verify-replay "$RUN/source-b/argv" "$RUN/debug.manifest" "$RUN/debug.profile"
capture "$RUN/wrong-policy" "$RUN/driver" --verify-semantic "$RUN/source-a/argv" "$RUN/direct.manifest" "$RUN/direct.profile"
test "$(cat "$RUN/wrong-policy.status")" = 1
grep -Fq 'GNU build ID digest mismatch' "$RUN/wrong-policy.err"
TYPELISP_SYSROOT=none capture "$RUN/debug-run" denied "$TL" run "$RUN/argv.tl" -g --opt-level 1 --stdlib-root stdlib -- hello
test "$(cat "$RUN/debug-run.status")" = 37
test "$(cat "$RUN/debug-run.out")" = 'argument hello'
for state in Built Fresh; do
    TYPELISP_SYSROOT=none TYPELISP_LINUX_CC="$RUN/deny/configured-cc" PATH="$RUN/no-ld" \
        "$TL" build -g --manifest-path "$RUN/pkg/typelisp.pkg" > "$RUN/pkg.log"
    grep -F "$state $RUN/pkg/target/dev/closed" "$RUN/pkg.log"
done
grep -Fq 'typelisp-freestanding-linux-x86_64-dwarf-v1' "$RUN/pkg/target/dev/closed.runtime-inputs"
verify_note "$RUN/pkg/target/dev/closed" "$RUN/debug.manifest" "$RUN/debug.profile"
llvm-dwarfdump --verify "$RUN/pkg/target/dev/closed"
test ! -e "$ELF_DENIED"

# A native linker input without a selected toolchain profile is rejected
# deterministically before output creation (#7424): poisoned TYPELISP_LINUX_CC
# is never probed and the earlier image stays untouched.
capture "$RUN/crt" env XDG_CONFIG_HOME="$RUN/empty-config" TYPELISP_LINUX_CC="$RUN/deny/configured-cc" \
    PATH="$RUN/deny:$PATH" "$TL" build --debug "$RUN/argv.tl" --link-lib c \
    -o "$RUN/source-a/argv"
test "$(cat "$RUN/crt.status")" != 0
grep -Fq "selected Linux toolchain profile" "$RUN/crt.err"
cmp "$RUN/source-a/argv" "$RUN/source-b/argv"
test ! -e "$ELF_DENIED"

# Cross the standalone reader's 64 MiB default using a real compiler object.
truncate -s 65M "$RUN/blob"
printf '\052' | dd of="$RUN/blob" bs=1 seek=$((65*1024*1024-1)) conv=notrunc status=none
cat > "$RUN/large.tl" <<'TL'
(include-bin payload "blob")
(define (main) : i64 (cast (array-ref payload (- (array-length payload) 1)) : i64))
TL
denied "$TL" build --no-prebuilt-stdlib "$RUN/large.tl" -o "$RUN/large"
capture "$RUN/large-run" "$RUN/large"
test "$(cat "$RUN/large-run.status")" = 42
test ! -e "$ELF_DENIED"

# An unsuccessful selected link cannot damage an earlier executable.
cat > "$RUN/missing.tl" <<'TL'
(unsafe (extern (missing) : i64 (:symbol "missing_static_link_definition")))
(define (main) : i64 (unsafe (missing)))
TL
capture "$RUN/missing" denied "$TL" build "$RUN/missing.tl" -o "$RUN/repeat"
test "$(cat "$RUN/missing.status")" != 0
grep -q '^error\[E0801\]: undefined reference to missing_static_link_definition$' "$RUN/missing.err"
cmp "$RUN/argv.bin" "$RUN/repeat"
test ! -e "$ELF_DENIED"

# Re-seal the exact public fixture, then isolate each frame with binary
# mutations on one fixed ELF image and compare all bytes outside the note.
zero_descriptor "$RUN/argv.bin" "$(note_descriptor "$RUN/argv.bin")" > "$RUN/unsealed"
"$RUN/driver" --seal-semantic "$RUN/unsealed" "$RUN/direct.manifest" "$RUN/direct.profile" "$RUN/resealed"
cmp "$RUN/argv.bin" "$RUN/resealed"
capture "$RUN/rejected" "$RUN/driver" --seal-semantic \
    "$RUN/argv.bin" "$RUN/direct.manifest" "$RUN/direct.profile" "$RUN/rejected-image"
test "$(cat "$RUN/rejected.status")" = 1
grep -Fq 'GNU build ID descriptor is not zero' "$RUN/rejected.err"
test ! -e "$RUN/rejected-image"
printf '\000AB' > "$RUN/manifest"
printf '\377DE' > "$RUN/profile"
printf '\000XB' > "$RUN/manifest-mutated"
printf '\377XE' > "$RUN/profile-mutated"
for row in 'manifest profile' 'manifest-mutated profile' 'manifest profile-mutated'; do
    set -- $row
    sealed="$RUN/$1-$2"
    "$RUN/driver" --seal-semantic "$RUN/unsealed" "$RUN/$1" "$RUN/$2" "$sealed"
    verify_note "$sealed" "$RUN/$1" "$RUN/$2"
    zero_descriptor "$sealed" "$(note_descriptor "$sealed")" > "$RUN/normalized"
    cmp "$RUN/unsealed" "$RUN/normalized"
done
for row in 'manifest-mutated profile' 'manifest profile-mutated'; do
    set -- $row
    capture "$RUN/rejected" "$RUN/driver" --verify-semantic "$RUN/manifest-profile" "$RUN/$1" "$RUN/$2"
    test "$(cat "$RUN/rejected.status")" = 1
    grep -Fq 'GNU build ID digest mismatch' "$RUN/rejected.err"
    if cmp -s "$RUN/manifest-profile" "$RUN/$1-$2"; then exit 1; fi
done

# Full compiler ET_REL input. Only the explicit -S route drops DWARF.
bt_source=tests/integration/fatal_backtrace.tl
"$TL" compile "$bt_source" --no-prebuilt-stdlib --stdlib-root stdlib --debug --opt-level 0 -o "$RUN/bt.s"
"$TL" assemble "$RUN/bt.s" -o "$RUN/bt.o"
ld -static -e _tl_start --gc-sections -z start-stop-gc "$RUN/bt.o" -o "$RUN/bt.gnu"
"$TL" build tools/linker-bench/driver.tl --stdlib-root src --stdlib-root stdlib -o "$RUN/static-elf"
denied "$RUN/static-elf" "$RUN/bt.o" -o "$RUN/bt.full"
denied "$RUN/static-elf" --phase-profile "$RUN/bt.o" -o "$RUN/bt.full-profiled" 2>"$RUN/bt.full-phases"
cmp "$RUN/bt.full" "$RUN/bt.full-profiled"
llvm-dwarfdump --verify "$RUN/bt.full"
sh scripts/verify-static-elf-dwarf.sh "$TL" "$RUN/static-elf" "$RUN" "$RUN/driver"
sh scripts/verify-static-elf-eh-frame-mixed.sh "$TL" "$RUN/static-elf" "$RUN"
denied "$RUN/static-elf" -S "$RUN/bt.o" -o "$RUN/bt.internal"
denied "$RUN/static-elf" --phase-profile --strip-debug "$RUN/bt.o" -o "$RUN/bt.profiled" 2>"$RUN/bt.phases"
cmp "$RUN/bt.internal" "$RUN/bt.profiled"
# Keep the scoped backtrace-only route as a separate regression.
sed -E '/^[[:space:]]*\.(cfi_|tl_dwarf_|loc[[:space:]])/d' "$RUN/bt.s" > "$RUN/bt.tables.s"
"$TL" assemble "$RUN/bt.tables.s" -o "$RUN/bt.tables.o"
if readelf -WS "$RUN/bt.tables.o" | grep -Eq ' \.(debug_|eh_frame )'; then exit 1; fi
denied "$RUN/driver" "$RUN/bt.tables.o" '' "$RUN/bt.tables"
capture "$RUN/table-only" env TYPELISP_BACKTRACE=full "$RUN/bt.tables"
test "$(cat "$RUN/table-only.status")" = 134
for backend in gnu internal full; do
    capture "$RUN/bt-$backend" env TYPELISP_BACKTRACE=full "$RUN/bt.$backend"
    test "$(cat "$RUN/bt-$backend.status")" = 134
    # The final frame is unnamed. Its address depends on segment layout.
    sed -E 's/<unknown> \(0x[0-9a-f]+\)/<unknown> (address)/' "$RUN/bt-$backend.err" > "$RUN/$backend.frames"
done
cmp "$RUN/gnu.frames" "$RUN/internal.frames"
cmp "$RUN/gnu.frames" "$RUN/full.frames"
grep -Fq 'fatal_backtrace.tl::backtrace-leaf at tests/integration/fatal_backtrace.tl:7:3' "$RUN/internal.frames"
grep -Fq '[repeated 3 frames]' "$RUN/internal.frames"
grep -Fq 'main at tests/integration/fatal_backtrace.tl:28:3' "$RUN/internal.frames"
mkdir "$RUN/strip"
"$RUN/driver" --benchmark-frames "$RUN/strip/manifest" "$RUN/strip/profile" "$RUN/bt.o"
cmp "$RUN/direct.profile" "$RUN/strip/profile"
denied "$RUN/static-elf" -S --build-id=fast "$RUN/bt.o" -o "$RUN/bt.fast"
cmp "$RUN/bt.internal" "$RUN/bt.fast"
denied "$RUN/static-elf" -S --build-id=sha256 "$RUN/bt.o" -o "$RUN/bt.sha"
denied "$RUN/static-elf" -S --build-id=sha256 --phase-profile "$RUN/bt.o" -o "$RUN/bt.sha-profiled" 2>"$RUN/sha.phases"
denied "$RUN/static-elf" -S --build-id=sha256 --link-explain "$RUN/sha.explain" "$RUN/bt.o" -o "$RUN/bt.sha-explained"
cmp "$RUN/bt.sha" "$RUN/bt.sha-profiled"
cmp "$RUN/bt.sha" "$RUN/bt.sha-explained"
descriptor=$(note_descriptor "$RUN/bt.sha")
semantic_transcript "$RUN/bt.sha" "$RUN/strip/manifest" "$RUN/strip/profile" > "$RUN/transcript"
test "$(sha256sum "$RUN/transcript" | cut -d' ' -f1)" = "$(readelf -n "$RUN/bt.sha" | awk '/Build ID:/ {print $NF}')"
zero_descriptor "$RUN/bt.sha" "$descriptor" > "$RUN/sha.normalized"
zero_descriptor "$RUN/bt.fast" "$(note_descriptor "$RUN/bt.fast")" > "$RUN/fast.normalized"
cmp "$RUN/sha.normalized" "$RUN/fast.normalized"
for style in fast sha256; do
    capture "$RUN/rejected" "$RUN/static-elf" -r "--build-id=$style" "$RUN/bt.o" -o "$RUN/rel.o"
    test "$(cat "$RUN/rejected.status")" = 2
    grep -Fq -- '-r takes no --build-id' "$RUN/rejected.err"
    test ! -e "$RUN/rel.o"
done
for binary in "$RUN/bt.internal" "$RUN/bt.full" "$RUN/dwarf/0.elf" "$RUN/dwarf/2.elf"; do
    frame_dir="$RUN/dwarf"
    if test "$binary" = "$RUN/bt.internal"; then frame_dir="$RUN/strip"; fi
    verify_note "$binary" "$frame_dir/manifest" "$frame_dir/profile"
    "$RUN/driver" --verify-semantic "$binary" "$frame_dir/manifest" "$frame_dir/profile"
    "$RUN/driver" --verify-replay "$binary" "$frame_dir/manifest" "$frame_dir/profile"
done
# The runtime bounds each displayed name. Other frames remain available.
awk 'BEGIN { for (i=0;i<4100;i++) name=name "a" } { gsub(/backtrace-middle/,name); print }' "$bt_source" > "$RUN/long.tl"
"$TL" compile "$RUN/long.tl" --debug --opt-level 0 --no-prebuilt-stdlib --stdlib-root stdlib -o "$RUN/long.s"
"$TL" assemble "$RUN/long.s" -o "$RUN/long.o"
denied "$RUN/static-elf" "$RUN/long.o" -o "$RUN/long"
capture "$RUN/long-run" env TYPELISP_BACKTRACE=full "$RUN/long"
test "$(cat "$RUN/long-run.status")" = 134
for frame in backtrace-recurse backtrace-outer; do
    grep -Fq "::$frame at " "$RUN/long-run.err"
done
# Independently check the changed image against the stored whole-file digest.
changed="$RUN/dwarf/changed.elf"
descriptor=$(note_descriptor "$changed")
changed_id=$(fast_id "$changed" "$RUN/dwarf/manifest" "$RUN/dwarf/profile")
test "$changed_id" != \
    "$(readelf -n "$changed" | awk '/Build ID:/ {print $NF}')"
cp "$RUN/bt.internal" "$RUN/bt.previous"
reject_backtrace() {
    capture "$RUN/bt-rejected" denied "$RUN/driver" "$1" '' "$RUN/bt.previous"
    test "$(cat "$RUN/bt-rejected.status")" = 1
    grep -Fq "$2" "$RUN/bt-rejected.err"
    cmp "$RUN/bt.previous" "$RUN/bt.internal"
}
objcopy --rename-section .debug_info=.debug_unsupported "$RUN/bt.o" "$RUN/bt.unsupported.o"
reject_backtrace "$RUN/bt.unsupported.o" 'unsupported ELF section: .debug_unsupported'
sed -E 's/<unknown> \(0x[0-9a-f]+\)/<unknown> (address)/' "$RUN/table-only.err" > "$RUN/table-only.frames"
cmp "$RUN/table-only.frames" "$RUN/internal.frames"

frame_rows() {
    text_addr=$(readelf -WS "$1" | awk '/ \.text +PROGBITS / {sub(/^.* \.text +PROGBITS +/, ""); print $1}')
    readelf -wF "$1" > "$RUN/readelf.frames"
    grep -q ' FDE ' "$RUN/readelf.frames"
    awk -v base="$((0x$text_addr))" '
        function hex(s,    i,n) {
            for (i=1; i<=length(s); i++) n=16*n+index("0123456789abcdef",substr(s,i,1))-1
            return n
        }
        $4 == "CIE" { in_fde=0; print $4, $5, $6, $7, $8 }
        $4 == "FDE" {
            in_fde=1
            split(substr($6,4),pc,/[.][.]/)
            print "FDE",hex(pc[1])-base,hex(pc[2])-base
            next
        }
        $1 == "LOC" { $1=$1; print }
        $1 ~ /^[[:xdigit:]]+$/ && $2 ~ /^[a-z]/ {
            $1=hex($1)-(in_fde ? base : 0)
            print
        }
    ' "$RUN/readelf.frames"
}

for level in 0 2; do
    obj="$RUN/params-$level.o"
    exe="$RUN/params-$level"
    "$TL" compile tests/fixtures/dwarf-parameters/main.tl --no-prebuilt-stdlib --stdlib-root stdlib --debug --opt-level "$level" -o "$exe.s"
    "$TL" assemble "$exe.s" -o "$obj"
    ld -static -e _tl_start --gc-sections -z start-stop-gc "$obj" -o "$exe.gnu"
    denied "$RUN/static-elf" -S "$obj" -o "$exe"
    "$exe"
    frame_rows "$exe.gnu" > "$exe.gnu.rows"
    frame_rows "$exe" > "$exe.rows"
    cmp "$exe.gnu.rows" "$exe.rows"
    readelf -WS "$exe" > "$exe.sections"
    grep -Eq '\.eh_frame +PROGBITS .* A +0 +0 +8$' "$exe.sections"
    if grep -q ' \.debug_' "$exe.sections"; then exit 1; fi
done
# Inspect both optimized and unoptimized full images against GNU frame rows.
for level in 0 2; do
    frame_rows "$RUN/dwarf/$level.elf" > "$RUN/params-$level.full.rows"
    cmp "$RUN/params-$level.gnu.rows" "$RUN/params-$level.full.rows"
done
for binary in "$RUN/params-0" "$RUN/params-0.gnu"; do
    DEBUGINFOD_URLS='' gdb -nx -q -batch -ex 'break *_tl_helper_helper_probe' -ex run -ex bt \
        "$binary" > "$binary.gdb"
    case $binary in
        *.gnu) grep -Eq '^#0 .*helper.tl::helper/probe' "$binary.gdb" ;;
        *) grep -Eq '^#0 .*_tl_helper_helper_probe' "$binary.gdb" ;;
    esac
    grep -Eq '^#1 .*main' "$binary.gdb"
done

owners=tools/elf-static-oracle/backtrace-owners.s.in
as -mx86-used-note=no "$owners" -o "$RUN/owners.o"
# The dead row is the sole reference to an otherwise extractable archive
# member. Extracting it would introduce a duplicate entry point.
printf '.globl _tl_start,metadata_only\n.text\n_tl_start: ret\nmetadata_only: ret\n' > "$RUN/bt-member.s"
as -mx86-used-note=no "$RUN/bt-member.s" -o "$RUN/bt-member.o"
ar crs "$RUN/bt.a" "$RUN/bt-member.o"
denied "$RUN/driver" "$RUN/owners.o" "$RUN/bt.a" "$RUN/owners"
readelf -p tl_backtrace_string_data "$RUN/owners" | grep -Eq '^  \[ *0\] +live-namelive.tl$'
readelf -WS "$RUN/owners" | grep -Eq 'tl_backtrace_string_data +PROGBITS +[[:xdigit:]]+ +[[:xdigit:]]+ +000010 '
readelf -WS "$RUN/owners" | grep -Eq 'tl_backtrace_map_data +PROGBITS +[[:xdigit:]]+ +[[:xdigit:]]+ +000040 '
readelf -Ws "$RUN/owners" | awk '/__(start|stop)_tl_backtrace_(map|string)_data$/ {if ($6 != "HIDDEN") exit 1; n++} END {if (n != 4) exit 1}'
sed -e 's/\.quad .Ldead, .Ldead_end/.quad metadata_only, .Ldead_end/' \
    -e 's/discarded-name/discarded-name-now-longer/' "$owners" > "$RUN/bt-dead.s"
as -mx86-used-note=no "$RUN/bt-dead.s" -o "$RUN/bt-dead.o"
denied "$RUN/driver" "$RUN/bt-dead.o" "$RUN/bt.a" "$RUN/bt-dead"
cmp "$RUN/owners" "$RUN/bt-dead"

record=tools/elf-static-oracle/unwind-record.s.in
as -mx86-used-note=no "$record" -o "$RUN/record.o"
as -mx86-used-note=no tools/elf-static-oracle/unwind-owners.s.in -o "$RUN/unwind-owners.o"
denied "$RUN/static-elf" -S "$RUN/unwind-owners.o" "$RUN/record.o" "$RUN/bt.a" -o "$RUN/combined"
"$RUN/combined"
readelf -wf "$RUN/combined" > "$RUN/combined.frames"
test "$(grep -c ' FDE ' "$RUN/combined.frames")" = 2
test "$(grep -c ' CIE$' "$RUN/combined.frames")" = 1
readelf -Ws "$RUN/combined" > "$RUN/combined.syms"
if grep -Eq ' (unused|metadata_only)$' "$RUN/combined.syms"; then exit 1; fi
for name in _tl_start live_leaf; do
    pc=$(awk -v name="$name" '$NF == name {print $2}' "$RUN/combined.syms")
    grep -Fq "pc=$pc.." "$RUN/combined.frames"
done

# A named FDE target belongs to its physical COMDAT, even when it loses.
sed 's/^\.text$/.section .text.leaf,"axG",@progbits,live_leaf,comdat; nop/' "$record" > "$RUN/leaf.s"
as -mx86-used-note=no "$RUN/leaf.s" -o "$RUN/leaf.o"
sed -e 's/live_leaf: ret/live_leaf: nop; nop; ret/' -e 's/^\.long 1$/.long 3/' "$RUN/leaf.s" > "$RUN/leaf-wide.s"
as -mx86-used-note=no "$RUN/leaf-wide.s" -o "$RUN/leaf-wide.o"
sed 's/^\.long 1$/.long 2/' "$RUN/leaf.s" > "$RUN/leaf-bad.s"
as -mx86-used-note=no "$RUN/leaf-bad.s" -o "$RUN/leaf-bad.o"
printf '.text\n.globl _tl_start\n_tl_start: jmp live_leaf\n' > "$RUN/leaf-entry.s"
as -mx86-used-note=no "$RUN/leaf-entry.s" -o "$RUN/leaf-entry.o"
for mode in normal profiled stripped; do
    set --
    case "$mode" in profiled) set -- --phase-profile ;; stripped) set -- -S ;; esac
    denied "$RUN/static-elf" "$@" "$RUN/leaf-entry.o" "$RUN/leaf.o" "$RUN/leaf-wide.o" -o "$RUN/leaf-ok-$mode"
    readelf -wf "$RUN/leaf-ok-$mode" > "$RUN/leaf.frames"
    test "$(grep -c ' FDE ' "$RUN/leaf.frames")" = 1
    for first in leaf leaf-bad; do
        case "$first" in leaf) second=leaf-bad ;; leaf-bad) second=leaf ;; esac
        capture "$RUN/leaf-error" denied "$RUN/static-elf" "$@" "$RUN/leaf-entry.o" \
            "$RUN/$first.o" "$RUN/$second.o" -o "$RUN/bt.previous"
        test "$(cat "$RUN/leaf-error.status")" = 1
        grep -Fq 'FDE range outside code owner' "$RUN/leaf-error.err"
        cmp "$RUN/bt.previous" "$RUN/bt.internal"
    done
done

bad_frame() {
    sed "$1" "$record" > "$RUN/bad-frame.s"
    as -mx86-used-note=no "$RUN/bad-frame.s" -o "$RUN/bad-frame.o"
    capture "$RUN/bad-frame" denied "$RUN/static-elf" -S "$RUN/unwind-owners.o" "$RUN/bad-frame.o" -o "$RUN/bt.previous"
    test "$(cat "$RUN/bad-frame.status")" = 1
    grep -Fq "$2" "$RUN/bad-frame.err"
    cmp "$RUN/bt.previous" "$RUN/bt.internal"
}
bad_frame 's/0x1b/0x03/' 'eh_frame:'
bad_frame 's/^\.long \.-\.Lcie$/.long 1/' 'eh_frame:'
bad_frame 's/^\.long live_leaf-\.$/.long 0/' 'missing FDE relocation'
bad_frame 's/^\.long live_leaf-\.$/.long live_leaf/' 'expected PC32'
bad_frame 's/^\.long live_leaf-\.$/.long live_leaf+0x7fffffffffffffff-./' 'outside code owner'
bad_frame 's/^\.long live_leaf-\.$/.reloc ., R_X86_64_PC32, live_leaf\n.long live_leaf-./' 'duplicate FDE relocation'

bad_row() {
    sed "$1" "$owners" > "$RUN/bt-invalid.s"
    as -mx86-used-note=no "$RUN/bt-invalid.s" -o "$RUN/bt-invalid.o"
    reject_backtrace "$RUN/bt-invalid.o" "$2"
}
bad_row 's/^\.quad _tl_start$/.quad .Ldead/' 'backtrace code endpoint outside owner'
bad_row 's/^\.quad .Llive_end$/.quad .Llive_end+1/' 'backtrace address outside target section'
bad_row 's/^\.quad .Llive_end$/.quad _tl_start/' 'empty or reversed backtrace code range'
bad_row 's/^\.quad .Lname, 9$/.quad .Lname, -1/' 'invalid backtrace string span'
bad_row 's/^\.quad .Lpath, 7$/.quad .Lpath+1, 7/' 'invalid backtrace string span'
bad_row 's/^\.quad .Llive_end$/.quad 0/' 'missing backtrace map relocation'
bad_row 's/^\.quad _tl_start$/.long _tl_start, 0/' 'invalid backtrace map relocation'
test ! -e "$ELF_DENIED"

binary="$RUN/argv.bin"
descriptor=$(note_descriptor "$binary")

overwrite() {
    cp "$binary" "$RUN/corrupt"
    printf '%b' "$2" | dd of="$RUN/corrupt" bs=1 seek="$1" conv=notrunc status=none
}

reject_id() {
    capture "$RUN/rejected" "$RUN/driver" --verify-semantic \
        "$RUN/corrupt" "$RUN/direct.manifest" "$RUN/direct.profile"
    test "$(cat "$RUN/rejected.status")" = 1
    grep -Fq "$1" "$RUN/rejected.err"
}

# A zeroed descriptor and a changed byte outside it must both be rejected.
cp "$binary" "$RUN/corrupt"
dd if=/dev/zero of="$RUN/corrupt" bs=1 seek="$descriptor" count=32 conv=notrunc status=none
reject_id 'digest mismatch'
overwrite 63 '\0377'
reject_id 'header tables'
# Change a byte outside the descriptor and the headers.
overwrite 2000 '\0377'
reject_id 'digest mismatch'

# Derive the table offsets with the host ELF reader and mutate just one field.
sh=$(readelf -h "$binary" | awk '/Start of section headers:/ {print $5}')
ph=$(readelf -h "$binary" | awk '/Start of program headers:/ {print $5}')
for field in "$((descriptor - 16))" "$((descriptor - 12))" "$((descriptor - 8))" "$((descriptor - 1))"; do
    overwrite "$field" '\0377'
    reject_id 'invalid GNU build ID note'
done
cp "$binary" "$RUN/corrupt"
dd if="$binary" of="$RUN/corrupt" bs=1 skip="$((ph + 5 * 56))" seek="$((ph + 6 * 56))" count=56 conv=notrunc status=none
reject_id 'duplicate GNU build ID segment'
overwrite "$((ph + 5 * 56))" '\0000'
reject_id 'missing GNU build ID segment'
overwrite "$((ph + 5 * 56 + 8))" '\0001'
reject_id 'GNU build ID segment'
cp "$binary" "$RUN/corrupt"
dd if="$binary" of="$RUN/corrupt" bs=1 skip="$((sh + 7 * 64))" seek="$((sh + 6 * 64))" count=64 conv=notrunc status=none
reject_id 'duplicate GNU build ID section'
cp "$binary" "$RUN/corrupt"
dd if=/dev/zero of="$RUN/corrupt" bs=1 seek="$((sh + 7 * 64))" count=4 conv=notrunc status=none
printf '\001' | dd of="$RUN/corrupt" bs=1 seek="$((sh + 7 * 64 + 4))" conv=notrunc status=none
reject_id 'missing GNU build ID section'
cp "$binary" "$RUN/corrupt"
dd if="$binary" of="$RUN/corrupt" bs=1 skip="$((sh + 7 * 64 + 24))" seek="$((sh + 1 * 64 + 24))" count=8 conv=notrunc status=none
reject_id 'section range near GNU build ID'
overwrite "$((sh + 7 * 64 + 48))" '\0010'
reject_id 'GNU build ID section'
overwrite "$((sh + 7 * 64 + 24))" '\0000\0000'
reject_id 'GNU build ID section range'
overwrite "$((sh + 7 * 64 + 31))" '\0377'
reject_id 'GNU build ID section range'
overwrite "$((sh + 7 * 64))" '\0377\0377\0377\0377'
reject_id 'section name offset'
cp "$binary" "$RUN/corrupt"
truncate -s "$((descriptor + 31))" "$RUN/corrupt"
reject_id 'header tables'
: > "$RUN/corrupt"
reject_id 'image size'

# The compiler must still select CRT startup and a native provider when an
# explicit library requires them.
# Explicit C-library link under a selected sealed dyn-nonpie host profile (#7424).
mkdir -p "$RUN/host-cfg" "$RUN/host-probes"
ELF_HOST_CC=$(readlink -f "$(command -v gcc || command -v clang)")
ELF_HOST_DIALECT=gcc
case "$(basename "$ELF_HOST_CC")" in
    *clang*) ELF_HOST_DIALECT=clang ;;
esac
XDG_CONFIG_HOME="$RUN/host-cfg" "$TL" toolchain discover-linux \
    --driver "$ELF_HOST_CC" --dialect "$ELF_HOST_DIALECT" \
    --scratch "$RUN/host-probes" --runtime-floor 2.17 \
    --profile-id static-elf-host --store --select dyn-nonpie >/dev/null
cat > "$RUN/native.tl" <<'TL'
(unsafe (extern (pid) : i32 (:symbol "getpid")))
(define (main) : i64 (if (> (unsafe (pid)) (cast 0 : i32)) 42 1))
TL
XDG_CONFIG_HOME="$RUN/host-cfg" "$TL" build "$RUN/native.tl" --link-lib c -o "$RUN/native"
capture "$RUN/native-run" "$RUN/native"
test "$(cat "$RUN/native-run.status")" = 42

for pair in '2 2147483648' '2 -2147483649' '2 9223372036854775807' '10 -1' '11 2147483648'; do
    set -- $pair
    case $1 in 2) kind=R_X86_64_PC32; symbol=_tl_start;; 10) kind=R_X86_64_32; symbol=zero;; 11) kind=R_X86_64_32S; symbol=zero;; esac
    cat > "$RUN/overflow.s" <<ASM
.text
.globl _tl_start
_tl_start: .long 0
.set zero, 0
.reloc _tl_start, $kind, $symbol + $2
ASM
    as -mx86-used-note=no "$RUN/overflow.s" -o "$RUN/overflow.o"
    capture "$RUN/bad" "$RUN/driver" "$RUN/overflow.o" '' "$RUN/bad-image"
    test "$(cat "$RUN/bad.status")" != 0
    grep -q 'relocation overflow' "$RUN/bad.err"
    test ! -e "$RUN/bad-image"
done
echo 'Static ELF execution, layout, publication and range checks passed.'

# Both ends of each 32-bit interval are admissible and occupy exactly four bytes.
for row in 'PC32 -2147483648 00000080' 'PC32 2147483647 ffffff7f' '32 4294967295 ffffffff' '32S -2147483648 00000080'; do
    set -- $row
    case $1 in PC32) symbol=_tl_start;; *) symbol=zero;; esac
    cat > "$RUN/bound.s" <<ASM
.text
.globl _tl_start
_tl_start: .long 0
.set zero, 0
.reloc _tl_start, R_X86_64_$1, $symbol + $2
ASM
    as -mx86-used-note=no "$RUN/bound.s" -o "$RUN/bound.o"
    "$RUN/driver" "$RUN/bound.o" '' "$RUN/bound"
    readelf -x .text "$RUN/bound" | grep -q "$3"
    rm "$RUN/bound"
done
cat > "$RUN/overlap.s" <<'ASM'
.text
.globl _tl_start
_tl_start: .quad 0
.reloc _tl_start, R_X86_64_64, _tl_start
.reloc _tl_start+2, R_X86_64_PC32, _tl_start
ASM
as -mx86-used-note=no "$RUN/overlap.s" -o "$RUN/overlap.o"
capture "$RUN/bad" "$RUN/driver" "$RUN/overlap.o" '' "$RUN/bad-image"
test "$(cat "$RUN/bad.status")" != 0
grep -q 'overlapping static ELF relocations' "$RUN/bad.err"
test ! -e "$RUN/bad-image"

# Verify the readback against post-serialization corruption, including one
# byte of symbol table being mapped into what should be zero-initialized BSS.
cat > "$RUN/mutation.s" <<'ASM'
.text
.globl _tl_start
_tl_start: .quad space
.bss
space: .zero 16
ASM
as -mx86-used-note=no "$RUN/mutation.s" -o "$RUN/mutation.o"
"$RUN/driver" --mutations "$RUN/mutation.o"
"$RUN/driver" --mutations "$RUN/mutation.o" compact

# Layout only: .text contains an address and TPOFF32, never execute it.
# GNU strip ends RW at the last non-TLS byte. The gap belongs to NOBITS
# even if initialized data is the only input before the TLS template.
for bytes in 9 16; do
    for section in bss data; do
        stem="$RUN/tls-$section-$bytes"
        case $section in
            bss) init=".zero $bytes"; rw_file=0 ;;
            data) init=".fill $bytes,1,1"; rw_file=$bytes ;;
        esac
        cat > "$stem.s" <<ASM
.text
.globl _tl_start
_tl_start: .quad space
    .long word@tpoff
.$section
space: $init
.section .tbss,"awT",@nobits
.balign 16
word: .zero 16
ASM
        as -mx86-used-note=no "$stem.s" -o "$stem.o"
        "$RUN/driver" "$stem.o" '' "$stem.bin" compact
        stripped_images "$stem.bin"
        for image in "$stem.bin" "$stem.bin.stripped" "$stem.bin.llvm-stripped"; do
            readelf -WSlx .text "$image" > "$RUN/layout"
            grep -q ' 00000000 f0ffffff ' "$RUN/layout" # TPOFF = -16
            awk '
                $3 == ".bss" && $4 == "NOBITS" {print "0x" $7}
                $1 == "LOAD" && $7 == "RW" {print $3, $5}
                $1 == "TLS" {print $3, $5, $6, $NF}' "$RUN/layout" | (
                read -r bss
                read -r rw filesz
                read -r tls template block align
                test "$((bss))" = "$((16 - rw_file))"
                test "$((filesz))" = "$rw_file"
                test "$((tls))" = "$((rw + 16))"
                test "$((template))" = 0
                test "$((block))" = 16
                test "$((align))" = 16
                test "$((tls % align))" = 0
            )
        done
    done
done

# RW has no file pages. Its empty span and the TLS offset must remain
# inside the file after ordinary GNU strip, even for a multi-page BSS.
compact_image() {
    stripped_images "$1"
    for image in "$1" "$1.stripped" "$1.llvm-stripped"; do
        readelf -Wl "$image" | awk '
            $1 == "LOAD" {
                n++
                if (n == 1 && $7 == "R" && $8 != "E") ro++
                if (n == 2 && $7 == "RW" && $5 ~ /^0x0+$/) rw++
                if (n == 3 && $7 == "R" && $8 == "E") rx++
            }
            END { if (n != 3 || !ro || !rw || !rx) exit 1 }'
        capture "$RUN/compact" "$image" hello
        test "$(cat "$RUN/compact.status")" = "$2"
        test "$(cat "$RUN/compact.out")" = "$3"
    done
    test "$(readelf -n "$1")" = "$(readelf -n "$1.stripped")"
    test "$(readelf -n "$1")" = "$(readelf -n "$1.llvm-stripped")"
}

# Cross the RW/text gap with both absolute and PC-relative references.
cat > "$RUN/zero.s" <<'ASM'
.section cells,"aw",@progbits
.zero 32
.bss
.balign 4096
space: .zero 8192
.section .tbss,"awT",@nobits
.balign 16
word: .zero 16
.text
.globl _tl_start
_tl_start:
    mov $1, %edi
    movabs $__start_cells, %rax
    lea __stop_cells(%rip), %rcx
    sub %rax, %rcx
    cmp $32, %rcx
    jne 1f
    cmpq $0, (%rax)
    jne 1f
    movq $word@tpoff, %rcx
    cmp $-16, %ecx
    jne 1f
    movb $42, space+8191(%rip)
    movzbl space+8191(%rip), %edi
1:  mov $60, %eax
    syscall
ASM
sed 's/\.zero 32/.zero 24; .quad _tl_start/' "$RUN/zero.s" > "$RUN/relocated.s"
sed 's/\.zero 32/.zero 24; .quad 1/' "$RUN/zero.s" > "$RUN/mixed.s"
sed 's/\.zero 8192/.zero 8193/' "$RUN/zero.s" > "$RUN/tls-gap.s"
sed 's/\.zero 8192/.zero 8193/' "$RUN/mixed.s" > "$RUN/mixed-gap.s"
cat "$RUN/zero.s" > "$RUN/constructor.s"
printf '\n.section .init_array,"aw",@init_array\n.quad 0\n' >> "$RUN/constructor.s"
for case_name in zero relocated mixed tls-gap mixed-gap constructor; do
    stem="$RUN/$case_name"
    as -mx86-used-note=no "$stem.s" -o "$stem.o"
    "$RUN/driver" "$stem.o" '' "$stem.bin" compact
    "$RUN/driver" --mutations "$stem.o" compact
    if test "$case_name" = zero || test "$case_name" = tls-gap; then
        readelf -WS "$stem.bin" | grep -Eq '\.data +NOBITS '
        compact_image "$stem.bin" 42 ''
    else
        readelf -WS "$stem.bin" | grep -Eq '\.data +PROGBITS '
        readelf -Wl "$stem.bin" | awk '$1 == "LOAD" && ++n == 3 && $7 == "RW" && $5 !~ /^0x0+$/ {rw++} END {if (!rw) exit 1}'
        stripped_images "$stem.bin"
    fi
done

# The source route also exercises the runtime TLS block and relocated DWARF.
denied "$TL" build --debug --opt-level s --no-prebuilt-stdlib --stdlib-root stdlib "$RUN/argv.tl" -o "$RUN/zero-debug"
llvm-dwarfdump --verify "$RUN/zero-debug"
verify_note "$RUN/zero-debug" "$RUN/debug.manifest" "$RUN/debug.profile"
"$RUN/driver" --verify-replay "$RUN/zero-debug" "$RUN/debug.manifest" "$RUN/debug.profile"
compact_image "$RUN/zero-debug" 37 'argument hello'

# The file holds no page padding before `.text` or `.data`: each image below is
# smaller than a page, unless a section is aligned to one. Every variant
# exits 42, stripped by either tool or not.
packed_case() {
    stem="$RUN/packed-$1"
    cat > "$stem.s"
    as -mx86-used-note=no "$stem.s" -o "$stem.o"
    "$RUN/driver" "$stem.o" '' "$stem.bin" compact
    "$RUN/driver" --mutations "$stem.o" compact
    stripped_images "$stem.bin" "${2:-128}"
    for image in "$stem.bin" "$stem.bin.stripped" "$stem.bin.llvm-stripped"; do
        test "${2:-128}" != 128 || test "$(wc -c < "$image")" -lt 4096
        capture "$RUN/packed" "$image"
        test "$(cat "$RUN/packed.status")" = 42
    done
}
exit_edi='mov $60, %eax; syscall'
packed_case text <<ASM
.text
.globl _tl_start
_tl_start: mov \$42, %edi; $exit_edi
ASM
packed_case data <<ASM
.text
.globl _tl_start
_tl_start: mov x(%rip), %edi; $exit_edi
.data
x: .long 42
ASM
packed_case bss <<ASM
.text
.globl _tl_start
_tl_start: movl \$42, x(%rip); mov x(%rip), %edi; $exit_edi
.bss
x: .zero 8192
ASM
packed_case data-bss <<ASM
.text
.globl _tl_start
_tl_start: mov x(%rip), %edi; add y(%rip), %edi; $exit_edi
.data
x: .long 42
.bss
y: .zero 64
ASM
packed_case constructor <<ASM
.text
.globl _tl_start
_tl_start: mov \$__init_array_start, %rbx; call *(%rbx); mov x(%rip), %edi; $exit_edi
set: movl \$42, x(%rip); ret
.section .init_array,"aw",@init_array
.quad set
.bss
x: .zero 4
ASM
# The largest input alignment, a page, holds for the address, with RW after or
# (all zero) before text. A larger one is rejected.
for row in 'aligned 42 0' 'aligned-zero 0 42'; do
    set -- $row
    packed_case "$1" 4096 <<ASM
.section .text.big,"ax"
.balign 4096
.globl _tl_start
_tl_start:
    lea _tl_start(%rip), %rax; test \$4095, %eax; jnz 1f
    lea x(%rip), %rax; test \$4095, %eax; jnz 1f
    lea y(%rip), %rax; test \$4095, %eax; jnz 1f
    movl x(%rip), %edi; addl \$$3, y(%rip); addl y(%rip), %edi; $exit_edi
1:  mov \$1, %edi; $exit_edi
.data
.balign 4096
x: .long $2
.bss
.balign 4096
y: .zero 16
ASM
done
printf '.text\n.globl _tl_start\n_tl_start: ret\n.data\n.balign 8192\n.long 1\n' |
    as -mx86-used-note=no -o "$RUN/over-aligned.o"
capture "$RUN/bad" "$RUN/driver" "$RUN/over-aligned.o" '' "$RUN/bad-image"
test "$(cat "$RUN/bad.status")" != 0
grep -q 'ELF section exceeds layout limits' "$RUN/bad.err"
test ! -e "$RUN/bad-image"

# Only -Os packs, and a package relinks when just the level changes.
mkdir -p "$RUN/levels/src"
printf '(package (name "levels") (version "0.1.0") (kind "bin") (entry "src/main.tl"))\n' > "$RUN/levels/typelisp.pkg"
printf '(define (main) : i64 42)\n' > "$RUN/levels/src/main.tl"
for row in '2 4096' 's 128' '0 4096' 's 128'; do
    set -- $row
    denied "$TL" build --manifest-path "$RUN/levels/typelisp.pkg" --opt-level "$1" >/dev/null
    level_image=$(find "$RUN/levels/target" -type f -name levels)
    packed_loads "$level_image" "$2"
    capture "$RUN/level" "$level_image"
    test "$(cat "$RUN/level.status")" = 42
done

# A start/stop marker is provided only for an actual live output table.
cat > "$RUN/no-table.s" <<'ASM'
.text
.globl _tl_start
_tl_start: .quad __start_tl_abort_sites
.section .text.unused,"ax"
.byte 0
.section tl_abort_sites,"ao",@progbits,.text.unused
.byte 0
ASM
as -mx86-used-note=no "$RUN/no-table.s" -o "$RUN/no-table.o"
capture "$RUN/bad" "$RUN/driver" "$RUN/no-table.o" '' "$RUN/bad-image"
test "$(cat "$RUN/bad.status")" != 0
grep -q 'undefined reference to __start_tl_abort_sites' "$RUN/bad.err"
test ! -e "$RUN/bad-image"

# A tentative root is a request for an initialized archive definition.
cat > "$RUN/common.s" <<'ASM'
.comm x,4,4
.text
.globl _tl_start
_tl_start: mov x(%rip), %edi
mov $60, %eax
syscall
ASM
cat > "$RUN/strong.s" <<'ASM'
.data
.balign 4
.globl x
x: .long 43
ASM
as -mx86-used-note=no "$RUN/common.s" -o "$RUN/common.o"
as -mx86-used-note=no "$RUN/strong.s" -o "$RUN/strong-archive-member.o"
ar crs "$RUN/strong.a" "$RUN/strong-archive-member.o"
ld -static -e _tl_start --gc-sections "$RUN/common.o" "$RUN/strong.a" -o "$RUN/common.gnu"
"$RUN/driver" "$RUN/common.o" "$RUN/strong.a" "$RUN/common"
capture "$RUN/common-gnu" "$RUN/common.gnu"
capture "$RUN/common-run" "$RUN/common"
test "$(cat "$RUN/common-run.status")" = 43
cmp "$RUN/common-gnu.status" "$RUN/common-run.status"
ar crS "$RUN/unindexed.a" "$RUN/strong-archive-member.o"
capture "$RUN/unindexed" "$RUN/driver" "$RUN/common.o" "$RUN/unindexed.a" "$RUN/unindexed-image"
test "$(cat "$RUN/unindexed.status")" = 1
grep -F "$RUN/unindexed.a at byte 8: runtime archive has no symbol index" "$RUN/unindexed.err"
test ! -e "$RUN/unindexed-image"

# One rejected member advertises many common names. A function, weak data
# and another common do not supply initialized data for a tentative root.
# The same function must still satisfy an ordinary undefined reference.
cat > "$RUN/function.s" <<'ASM'
.text
.globl x
.type x,@function
x: mov $37, %eax
ret
ASM
i=0
while test "$i" -lt 96; do
    printf '.comm overlap%d,4,4\n' "$i" >> "$RUN/common.s"
    case $((i % 3)) in
      0) printf '.globl overlap%d\n.type overlap%d,@function\noverlap%d: ret\n' "$i" "$i" "$i" ;;
      1) printf '.data\n.weak overlap%d\n.type overlap%d,@object\noverlap%d: .long 7\n.text\n' "$i" "$i" "$i" ;;
      2) printf '.comm overlap%d,4,4\n' "$i" ;;
    esac >> "$RUN/function.s"
    i=$((i + 1))
done
echo '.type x,@object' >> "$RUN/strong.s"
cat > "$RUN/call.s" <<'ASM'
.text
.globl _tl_start
_tl_start: call x
mov %eax, %edi
mov $60, %eax
syscall
ASM
for obj in common function strong call; do
    as -mx86-used-note=no "$RUN/$obj.s" -o "$RUN/$obj.o"
done
readelf -Ws "$RUN/function.o" | grep -Eq ' FUNC +GLOBAL +DEFAULT +[0-9]+ x$'
readelf -Ws "$RUN/strong.o" | grep -Eq ' OBJECT +GLOBAL +DEFAULT +[0-9]+ x$'
ar crs "$RUN/mixed.a" "$RUN/function.o" "$RUN/strong.o"
for row in 'common 43' 'call 37'; do
    set -- $row
    ld -static -e _tl_start --gc-sections "$RUN/$1.o" "$RUN/mixed.a" -o "$RUN/$1.gnu"
    "$RUN/driver" "$RUN/$1.o" "$RUN/mixed.a" "$RUN/$1.mixed"
    capture "$RUN/gnu-run" "$RUN/$1.gnu"
    capture "$RUN/internal-run" "$RUN/$1.mixed"
    test "$(cat "$RUN/gnu-run.status")" = "$2"
    cmp "$RUN/gnu-run.status" "$RUN/internal-run.status"
done

# A strong TLS definition is extracted for a common request. Both linkers
# diagnose the type conflict before considering a later ordinary definition.
cat > "$RUN/tls-provider.s" <<'ASM'
.section .tbss,"awT",@nobits
.globl x
.type x,@tls_object
x: .zero 4
ASM
as -mx86-used-note=no "$RUN/tls-provider.s" -o "$RUN/tls-provider.o"
ar crs "$RUN/tls-first.a" "$RUN/tls-provider.o" "$RUN/strong.o"
capture "$RUN/tls-gnu" ld -static -e _tl_start --gc-sections "$RUN/common.o" "$RUN/tls-first.a" -o "$RUN/tls.gnu"
capture "$RUN/tls-owned" "$RUN/driver" "$RUN/common.o" "$RUN/tls-first.a" "$RUN/tls.owned"
test "$(cat "$RUN/tls-gnu.status")" != 0
test "$(cat "$RUN/tls-owned.status")" != 0
grep -q 'TLS definition' "$RUN/tls-gnu.err"
grep -q 'TLS/common symbol type mismatch: x' "$RUN/tls-owned.err"
test ! -e "$RUN/tls.owned"

# The peer has no incoming relocation. Its only root is group membership.
cat > "$RUN/group.s" <<'ASM'
.text
.globl _tl_start
_tl_start: jmp f
.section .text.f,"axG",@progbits,f,comdat
.globl f
f: ret
.section .rodata.g,"aG",@progbits,f,comdat
.globl g
g: .quad 4321
ASM
as -mx86-used-note=no "$RUN/group.s" -o "$RUN/group.o"
"$RUN/driver" "$RUN/group.o" '' "$RUN/group"
ld -static -e _tl_start --gc-sections "$RUN/group.o" -o "$RUN/group.gnu"
for binary in "$RUN/group" "$RUN/group.gnu"; do
    nm "$binary" | grep -Eq ' R g$'
done

# Each member requests its preceding member, across all 4096 index entries.
mkdir "$RUN/chain"
i=0
while test "$i" -lt 4096; do
    if test "$i" = 0; then body='mov $42, %edi; mov $60, %eax; syscall'
    else body="jmp v$((i - 1))"; fi
    printf '.text\n.globl v%d\nv%d: %s\n' "$i" "$i" "$body" |
        as -mx86-used-note=no -o "$RUN/chain/$(printf '%04d' "$i").o"
    i=$((i + 1))
done
ar crs "$RUN/chain.a" "$RUN"/chain/*.o
printf '.text\n.globl _tl_start\n_tl_start: jmp v4095\n' | as -mx86-used-note=no -o "$RUN/chain.o"
"$RUN/driver" "$RUN/chain.o" "$RUN/chain.a" "$RUN/chain-exe"
capture "$RUN/chain-run" "$RUN/chain-exe"
test "$(cat "$RUN/chain-run.status")" = 42

# Constructor arrays: numeric priorities (101, 200, 65535, and hand-named
# .init_array.5 before .init_array.00010) precede unprioritized entries in
# input order, across ld -r'd objects and an archive member. Start code walks
# fini from the end. Both linkers must print the same sequence.
ctor_cc=
for cc in gcc clang; do
    if command -v "$cc" >/dev/null 2>&1; then ctor_cc=$cc; break; fi
done
if test -n "$ctor_cc"; then
    for part in 1 2 3 4; do
        "$ctor_cc" -c -O1 -fno-pic -fno-pie -ffreestanding -fno-stack-protector \
            -fno-asynchronous-unwind-tables -fcf-protection=none -DPART=$part \
            -x c tools/elf-static-oracle/ctor-priority.c.in -o "$RUN/ctor$part.o"
    done
    ld -r "$RUN/ctor1.o" "$RUN/ctor2.o" "$RUN/ctor3.o" -o "$RUN/ctor.o"
    ar crs "$RUN/ctor.a" "$RUN/ctor4.o"
    ld -static -e _tl_start --gc-sections "$RUN/ctor.o" "$RUN/ctor.a" -o "$RUN/ctor.gnu"
    "$RUN/driver" "$RUN/ctor.o" "$RUN/ctor.a" "$RUN/ctor.internal" compact
    "$RUN/ctor.gnu" > "$RUN/ctor.gnu.out"
    "$RUN/ctor.internal" > "$RUN/ctor.internal.out"
    test "$(cat "$RUN/ctor.gnu.out")" = '-:1 -:3 | 5:3 10:2 101:1 200:1 200:2 200:4 65535:1 -:1 -:2 -:3 -:4 | f-:3 f-:1 f200:2 f101:4 f101:1 '
    cmp "$RUN/ctor.gnu.out" "$RUN/ctor.internal.out"
    stripped_images "$RUN/ctor.internal"
    for image in "$RUN/ctor.internal.stripped" "$RUN/ctor.internal.llvm-stripped"; do
        "$image" > "$RUN/ctor.stripped.out"
        cmp "$RUN/ctor.gnu.out" "$RUN/ctor.stripped.out"
    done
else
    echo 'Constructor-array oracle: SKIP, neither gcc nor clang is installed.'
fi
# Non-stdlib archives keep legacy section-eager extraction: a member reached
# only from dead code still runs its .init_array constructor, archive member
# order selects the first provider, and a dead-path duplicate still fails.
cat > "$RUN/dead-ctor-main.s" <<'ASM'
.data
.globl dead_ctor_ran
dead_ctor_ran: .long 0
.section .text.dead,"ax",@progbits
dead_caller:
  call dead_ctor_anchor
  ret
.text
.globl _tl_start
_tl_start:
  lea __init_array_start(%rip), %rbx
  lea __init_array_end(%rip), %r12
1:
  cmp %r12, %rbx
  jae 2f
  call *(%rbx)
  add $8, %rbx
  jmp 1b
2:
  mov dead_ctor_ran(%rip), %edi
  mov $60, %eax
  syscall
ASM
cat > "$RUN/dead-ctor-member.s" <<'ASM'
.text
.globl dead_ctor_anchor
dead_ctor_anchor: ret
dead_ctor_init:
  movl $55, dead_ctor_ran(%rip)
  ret
.section .init_array,"aw",@init_array
.balign 8
.quad dead_ctor_init
ASM
as -mx86-used-note=no "$RUN/dead-ctor-main.s" -o "$RUN/dead-ctor-main.o"
as -mx86-used-note=no "$RUN/dead-ctor-member.s" -o "$RUN/dead-ctor-member.o"
ar crs "$RUN/dead-ctor.a" "$RUN/dead-ctor-member.o"
ld -static -e _tl_start --gc-sections "$RUN/dead-ctor-main.o" "$RUN/dead-ctor.a" -o "$RUN/dead-ctor.gnu"
"$RUN/driver" "$RUN/dead-ctor-main.o" "$RUN/dead-ctor.a" "$RUN/dead-ctor.internal"
capture "$RUN/dead-ctor-gnu" "$RUN/dead-ctor.gnu"
capture "$RUN/dead-ctor-int" "$RUN/dead-ctor.internal"
test "$(cat "$RUN/dead-ctor-int.status")" = 55
cmp "$RUN/dead-ctor-gnu.status" "$RUN/dead-ctor-int.status"

printf '.text\n.globl _tl_start\n_tl_start: call pick\nmov %%eax, %%edi\nmov $60, %%eax\nsyscall\n' |
    as -mx86-used-note=no -o "$RUN/ord-main.o"
printf '.text\n.globl pick\npick: mov $11, %%eax\nret\n' | as -mx86-used-note=no -o "$RUN/ord1.o"
printf '.text\n.globl pick\npick: mov $22, %%eax\nret\n' | as -mx86-used-note=no -o "$RUN/ord2.o"
ar crs "$RUN/ord.a" "$RUN/ord1.o" "$RUN/ord2.o"
ld -static -e _tl_start --gc-sections "$RUN/ord-main.o" "$RUN/ord.a" -o "$RUN/ord.gnu"
"$RUN/driver" "$RUN/ord-main.o" "$RUN/ord.a" "$RUN/ord.internal"
capture "$RUN/ord-gnu" "$RUN/ord.gnu"
capture "$RUN/ord-int" "$RUN/ord.internal"
test "$(cat "$RUN/ord-int.status")" = 11
cmp "$RUN/ord-gnu.status" "$RUN/ord-int.status"

printf '.text\n.globl _tl_start,dup_sym\n_tl_start: mov $0, %%edi\nmov $60, %%eax\nsyscall\ndup_sym: ret\n.section .text.dead,"ax",@progbits\n.Ldead: call pull_dup\nret\n' |
    as -mx86-used-note=no -o "$RUN/dead-dup-main.o"
printf '.text\n.globl pull_dup,dup_sym\npull_dup: ret\ndup_sym: ret\n' |
    as -mx86-used-note=no -o "$RUN/dead-dup-member.o"
ar crs "$RUN/dead-dup.a" "$RUN/dead-dup-member.o"
capture "$RUN/dead-dup-gnu" ld -static -e _tl_start --gc-sections "$RUN/dead-dup-main.o" "$RUN/dead-dup.a" -o "$RUN/dead-dup.gnu"
capture "$RUN/dead-dup-int" "$RUN/driver" "$RUN/dead-dup-main.o" "$RUN/dead-dup.a" "$RUN/dead-dup.internal"
test "$(cat "$RUN/dead-dup-gnu.status")" != 0
test "$(cat "$RUN/dead-dup-int.status")" = 1
grep -Fq 'duplicate symbol: dup_sym' "$RUN/dead-dup-int.err"
test ! -e "$RUN/dead-dup.internal"

# C460 `.rodata.tl_pkg_ref` guards stay loud in both eager and live-only modes.
cat > "$RUN/c460-main.s" <<'ASM'
.text
.globl _tl_start
_tl_start:
  mov $0, %edi
  mov $60, %eax
  syscall
.section .rodata.tl_pkg_id,"a",@progbits
.globl __tl_pkg_id_demo
__tl_pkg_id_demo: .byte 0
.section .rodata.tl_pkg_ref,"a",@progbits
.balign 4
.long __tl_pkg_build_demo_deadbeef-.
ASM
cat > "$RUN/c460-guard.s" <<'ASM'
.section .rodata.tl_pkg_id,"a",@progbits
.globl __tl_pkg_id_demo,__tl_pkg_build_demo_deadbeef
__tl_pkg_id_demo: .byte 0
__tl_pkg_build_demo_deadbeef: .byte 0
ASM
as -mx86-used-note=no "$RUN/c460-main.s" -o "$RUN/c460-main.o"
as -mx86-used-note=no "$RUN/c460-guard.s" -o "$RUN/c460-guard.o"
ar crs "$RUN/c460.a" "$RUN/c460-guard.o"
capture "$RUN/c460-gnu" ld -static -e _tl_start --gc-sections "$RUN/c460-main.o" "$RUN/c460.a" -o "$RUN/c460.gnu"
capture "$RUN/c460-eager" "$RUN/driver" "$RUN/c460-main.o" "$RUN/c460.a" "$RUN/c460-eager.internal"
capture "$RUN/c460-live" "$RUN/driver" "$RUN/c460-main.o" "$RUN/c460.a" "$RUN/c460-live.internal" live
test "$(cat "$RUN/c460-gnu.status")" != 0
test "$(cat "$RUN/c460-eager.status")" = 1
test "$(cat "$RUN/c460-live.status")" = 1
grep -Fq 'duplicate symbol: __tl_pkg_id_demo' "$RUN/c460-eager.err"
grep -Fq 'duplicate symbol: __tl_pkg_id_demo' "$RUN/c460-live.err"
test ! -e "$RUN/c460-eager.internal"
test ! -e "$RUN/c460-live.internal"

# Live-only mode: (1) primary COMMON with no archive override drains cleanly;
# (2) watched archive COMMON overridden by a queued strong member leaves the
# overridden COMMON .bss unreached and retains only the strong section.
cat > "$RUN/live-comm-main.s" <<'ASM'
.comm buf, 16, 8
.text
.globl _tl_start
_tl_start:
  movq $42, buf+8(%rip)
  mov buf+8(%rip), %edi
  mov $60, %eax
  syscall
ASM
printf '.text\n.globl live_comm_unused\nlive_comm_unused: ret\n' |
    as -mx86-used-note=no -o "$RUN/live-comm-unused.o"
as -mx86-used-note=no "$RUN/live-comm-main.s" -o "$RUN/live-comm-main.o"
ar crs "$RUN/live-comm-unused.a" "$RUN/live-comm-unused.o"
ld -static -e _tl_start --gc-sections "$RUN/live-comm-main.o" "$RUN/live-comm-unused.a" -o "$RUN/live-comm.gnu"
"$RUN/driver" "$RUN/live-comm-main.o" "$RUN/live-comm-unused.a" "$RUN/live-comm" live
capture "$RUN/live-comm-gnu" "$RUN/live-comm.gnu"
capture "$RUN/live-comm-run" "$RUN/live-comm"
test "$(cat "$RUN/live-comm-run.status")" = 42
cmp "$RUN/live-comm-gnu.status" "$RUN/live-comm-run.status"
readelf -WS "$RUN/live-comm" | grep -Eq ' \.bss +NOBITS +[[:xdigit:]]+ +[[:xdigit:]]+ +000010 '

printf '.text\n.globl _tl_start\n_tl_start: mov x(%%rip), %%edi\nmov $60, %%eax\nsyscall\n' |
    as -mx86-used-note=no -o "$RUN/live-comm-ov-main.o"
printf '.comm x, 64, 16\n' | as -mx86-used-note=no -o "$RUN/live-comm-m1.o"
printf '.data\n.balign 16\n.globl x\n.type x, @object\nx: .long 42\n' |
    as -mx86-used-note=no -o "$RUN/live-comm-m2.o"
ar crs "$RUN/live-comm-ov.a" "$RUN/live-comm-m1.o" "$RUN/live-comm-m2.o"
ld -static -e _tl_start --gc-sections "$RUN/live-comm-ov-main.o" "$RUN/live-comm-ov.a" -o "$RUN/live-comm-ov.gnu"
"$RUN/driver" "$RUN/live-comm-ov-main.o" "$RUN/live-comm-ov.a" "$RUN/live-comm-ov" live
capture "$RUN/live-comm-ov-gnu" "$RUN/live-comm-ov.gnu"
capture "$RUN/live-comm-ov-run" "$RUN/live-comm-ov"
test "$(cat "$RUN/live-comm-ov-run.status")" = 42
cmp "$RUN/live-comm-ov-gnu.status" "$RUN/live-comm-ov-run.status"
readelf -WS "$RUN/live-comm-ov" | grep -Eq ' \.bss +NOBITS +[[:xdigit:]]+ +[[:xdigit:]]+ +000000 '
readelf -WS "$RUN/live-comm-ov" | grep -Eq ' \.data +PROGBITS +[[:xdigit:]]+ +[[:xdigit:]]+ +000004 '
ar crs "$RUN/live-comm-m1-only.a" "$RUN/live-comm-m1.o"
"$RUN/driver" "$RUN/live-comm-ov-main.o" "$RUN/live-comm-m1-only.a" "$RUN/live-comm-m1-only" live
capture "$RUN/live-comm-m1-only-run" "$RUN/live-comm-m1-only"
test "$(cat "$RUN/live-comm-m1-only-run.status")" = 0
readelf -WS "$RUN/live-comm-m1-only" | grep -Eq ' \.bss +NOBITS +[[:xdigit:]]+ +[[:xdigit:]]+ +000040 '
# Referenced boundaries of empty arrays are equal; unreferenced ones are
# absent. Legacy .ctors/.dtors are diagnosed rather than linked as data.
printf '.text\n.globl _tl_start\n_tl_start: mov $__init_array_end, %%edi\nsub $__init_array_start, %%edi\nadd $7, %%edi\nmov $60, %%eax\nsyscall\n' |
    as -mx86-used-note=no -o "$RUN/no-ctor.o"
"$RUN/driver" "$RUN/no-ctor.o" '' "$RUN/no-ctor"
capture "$RUN/no-ctor-run" "$RUN/no-ctor"
test "$(cat "$RUN/no-ctor-run.status")" = 7
test "$(nm "$RUN/no-ctor" | grep -c '_array_')" = 2
printf '.section .ctors,"aw"\n.quad 0\n.text\n.globl _tl_start\n_tl_start: ret\n' |
    as -mx86-used-note=no -o "$RUN/legacy-ctors.o"
capture "$RUN/legacy" "$RUN/driver" "$RUN/legacy-ctors.o" '' "$RUN/legacy-image"
test "$(cat "$RUN/legacy.status")" = 1
grep -F 'legacy .ctors/.dtors section is unsupported: .ctors' "$RUN/legacy.err"
test ! -e "$RUN/legacy-image"
# A priority past the ordering key's 2^29 limit is diagnosed; GCC emits at
# most 65535.
printf '.section .init_array.536870912,"aw",@init_array\n.quad 0\n.text\n.globl _tl_start\n_tl_start: ret\n' |
    as -mx86-used-note=no -o "$RUN/huge-priority.o"
capture "$RUN/huge" "$RUN/driver" "$RUN/huge-priority.o" '' "$RUN/huge-image"
test "$(cat "$RUN/huge.status")" = 1
grep -F 'constructor array priority exceeds 536870911: .init_array.536870912' "$RUN/huge.err"
test ! -e "$RUN/huge-image"

# Bounded static ELF inputs: sparse over-limit rejection before allocation,
# missing/malformed paths and nonregular FIFOs without hanging.
capture "$RUN/cap-missing-obj" "$RUN/driver" "$RUN/cap-no.o" '' "$RUN/cap-no-image"
test "$(cat "$RUN/cap-missing-obj.status")" = 1
grep -F 'cap-no.o' "$RUN/cap-missing-obj.err" >/dev/null
grep -F 'io: not found:' "$RUN/cap-missing-obj.err" >/dev/null
test ! -e "$RUN/cap-no-image"
capture "$RUN/cap-missing-archive" "$RUN/driver" "$RUN/main.o" "$RUN/cap-no.a" "$RUN/cap-no-a-image"
test "$(cat "$RUN/cap-missing-archive.status")" = 1
grep -F 'cap-no.a' "$RUN/cap-missing-archive.err" >/dev/null
grep -F 'io: not found:' "$RUN/cap-missing-archive.err" >/dev/null
test ! -e "$RUN/cap-no-a-image"
printf 'not an ELF object' > "$RUN/cap-bad.o"
capture "$RUN/cap-bad" "$RUN/driver" "$RUN/cap-bad.o" '' "$RUN/cap-bad-image"
test "$(cat "$RUN/cap-bad.status")" = 1
grep -F 'invalid ELF object' "$RUN/cap-bad.err" >/dev/null
test ! -e "$RUN/cap-bad-image"
printf 'not an archive' > "$RUN/cap-bad.a"
capture "$RUN/cap-bad-a" "$RUN/driver" "$RUN/main.o" "$RUN/cap-bad.a" "$RUN/cap-bad-a-image"
test "$(cat "$RUN/cap-bad-a.status")" = 1
grep -F 'unsupported archive signature' "$RUN/cap-bad-a.err" >/dev/null
test ! -e "$RUN/cap-bad-a-image"
truncate -s 5G "$RUN/cap-big.o"
cap_status=0
bash -c 'ulimit -v 4194304 && exec "$@"' _ "$RUN/driver" "$RUN/cap-big.o" '' "$RUN/cap-big-image" \
    > "$RUN/cap-big.log" 2>&1 || cap_status=$?
test "$cap_status" = 1
grep -F 'static ELF input exceeds reader capacity' "$RUN/cap-big.log" >/dev/null
test ! -e "$RUN/cap-big-image"
truncate -s 5G "$RUN/cap-big.a"
cap_status=0
bash -c 'ulimit -v 4194304 && exec "$@"' _ "$RUN/driver" "$RUN/main.o" "$RUN/cap-big.a" "$RUN/cap-big-a-image" \
    > "$RUN/cap-big-a.log" 2>&1 || cap_status=$?
test "$cap_status" = 1
grep -F 'archive exceeds input limit' "$RUN/cap-big-a.log" >/dev/null
test ! -e "$RUN/cap-big-a-image"
mkfifo "$RUN/cap-fifo.o" "$RUN/cap-fifo.a"
cap_status=0
timeout -k 2 15 "$RUN/driver" "$RUN/cap-fifo.o" '' "$RUN/cap-fifo-image" \
    > "$RUN/cap-fifo-o.log" 2>&1 || cap_status=$?
test "$cap_status" = 1 || { cat "$RUN/cap-fifo-o.log" >&2; exit 1; }
grep -F 'cap-fifo.o' "$RUN/cap-fifo-o.log" >/dev/null
test ! -e "$RUN/cap-fifo-image"
cap_status=0
timeout -k 2 15 "$RUN/driver" "$RUN/main.o" "$RUN/cap-fifo.a" "$RUN/cap-fifo-a-image" \
    > "$RUN/cap-fifo-a.log" 2>&1 || cap_status=$?
test "$cap_status" = 1 || { cat "$RUN/cap-fifo-a.log" >&2; exit 1; }
grep -F 'cap-fifo.a' "$RUN/cap-fifo-a.log" >/dev/null
test ! -e "$RUN/cap-fifo-a-image"
rm -f "$RUN/cap-big.o" "$RUN/cap-big.a" "$RUN/cap-fifo.o" "$RUN/cap-fifo.a"

echo 'Static ELF build/run, GNU parity, layout, relocation bounds and publication passed.'
