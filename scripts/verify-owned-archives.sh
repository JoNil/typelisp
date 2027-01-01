#!/usr/bin/env sh
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
GATE_FAIL_PREFIX='owned archive: '
. "$ROOT/scripts/lib-native-link.sh"
case "$#:${1:-}" in
    0: | 1:--package-only) ;;
    *) fail "usage: scripts/verify-owned-archives.sh [--package-only]" ;;
esac
native_link_detect_host
gate_compiler
gate_compiler_absolute

LLVM_AR=$(resolve_llvm_ar || :)
LLVM_NM=$(command -v llvm-nm || :)
LLD_LINK=$(command -v lld-link || command -v lld-link.exe || :)
if [ "$NL_HOST_OS" = windows ]; then
    [ -n "$LLVM_AR" ] || fail "missing llvm-ar"
    if [ -z "$LLVM_NM" ] && [ -x "$(dirname -- "$LLVM_AR")/llvm-nm.exe" ]; then
        LLVM_NM="$(dirname -- "$LLVM_AR")/llvm-nm.exe"
    fi
    [ -n "$LLVM_NM" ] || fail "missing llvm-nm"
    [ -n "$LLD_LINK" ] || fail "missing lld-link"
    LLD_LINK=$(to_unix_path "$LLD_LINK")
    AR=$LLVM_AR
    NM=$LLVM_NM
else
    AR=$(command -v ar)
    NM=$(command -v nm)
    LD=$(command -v ld)
    LD_LLD=$(command -v ld.lld || :)
fi

WORK="$ROOT/target/exp/owned-archive-oracle"
rm -rf "$WORK"
mkdir -p "$WORK/tools" "$WORK/no-tools" "$WORK/original/src" "$WORK/app/src"
for tool in ar llvm-ar ranlib as lib.exe; do
    printf '#!/bin/sh\nexit 97\n' > "$WORK/tools/$tool"
    chmod +x "$WORK/tools/$tool"
done

name=owned_archive_with_long_member_name
cat > "$WORK/original/typelisp.pkg" <<EOF_PKG
(package (name "$name") (version "1") (kind staticlib))
EOF_PKG
cat > "$WORK/original/src/lib.tl" <<'EOF_TL'
(define base : i64 40)
(define (answer) : i64 (+ base 2))
EOF_TL
cat > "$WORK/app/typelisp.pkg" <<'EOF_PKG'
(package (name "owned_archive_consumer") (version "1") (kind bin)
  (dependencies (producer "../lib")))
EOF_PKG
cat > "$WORK/app/src/main.tl" <<'EOF_TL'
(import producer.src.lib as lib)
(define (main) : i64 (+ (lib.answer) (- lib.base 40)))
EOF_TL

build() {
    "$COMPILER" build --manifest-path "$1/typelisp.pkg" --target "$2" \
        --no-prebuilt-stdlib --opt-level 0
}

linux="$WORK/lib/target/dev/lib$name.a"
windows="$WORK/lib/target/dev/$name.lib"
poison=$(to_windows_path "$WORK/no-tools/tool-must-not-run.exe")
build_producer() {
    PATH="$WORK/no-tools" TYPELISP_WINDOWS_CLANG="$poison" \
        TYPELISP_WINDOWS_LIB="$poison" TYPELISP_WINDOWS_LINK="$poison" \
        TYPELISP_LINUX_CC="$poison" build "$@"
}

verify_producer() (
    target=$1 artifact=$2 profile=$3
    build_producer "$WORK/original" "$target"
    first="$WORK/original/target/dev/${artifact##*/}"
    build_producer "$WORK/lib" "$target"
    cmp "$artifact" "$first"
    grep -F "$profile" "$artifact.runtime-inputs"
    grep -F 'in-process-assembler-exports' "$artifact.runtime-inputs"
    # Changing tool overrides on an unchanged producer must keep the archive fresh.
    cp "$artifact.runtime-inputs" "$WORK/first.runtime-inputs"
    build "$WORK/lib" "$target" > "$WORK/fresh.log"
    grep -F 'Fresh ' "$WORK/fresh.log" | grep -F "${artifact##*/}"
    cmp "$artifact.runtime-inputs" "$WORK/first.runtime-inputs"
    archive_bytes=$(wc -c < "$artifact")
    archive_sha256=$(sha256sum --binary < "$artifact")
    printf 'owned-archive-artifact\t%s\t%s\t%d\t%s\n' \
        "$target" "$profile" "$archive_bytes" "${archive_sha256%% *}"
)

mkdir -p "$WORK/lib/src"
cp "$WORK/original/typelisp.pkg" "$WORK/lib/typelisp.pkg"
cp "$WORK/original/src/lib.tl" "$WORK/lib/src/lib.tl"
verify_producer linux-x86_64 "$linux" gnu-ar-v1
verify_producer windows-x86_64 "$windows" ms-coff-lib-v1

expect_42() {
    status=0
    "$1" || status=$?
    [ "$status" -eq 42 ] || fail "expected exit 42, got $status from $1"
}
member="000_${name}_src_lib.o"
pkg_id="zzz_package_id_owned_5farchive_5fwith_5flong_5fmember_5fname.o"
expected_members=$(printf '%s\n%s' "$member" "$pkg_id")
[ "$("$AR" t "$linux" | tr -d '\r')" = "$expected_members" ] || fail "archive tool did not list the long GNU name and package id"
"$AR" p "$linux" "$member" > "$WORK/linux-member.o"
"$AR" p "$linux" "$pkg_id" > "$WORK/$pkg_id"
"$NM" --print-armap "$linux" > "$WORK/gnu-map"
cp "$WORK/linux-member.o" "$WORK/$member"
if [ "$NL_HOST_OS" = windows ]; then
    "$AR" --format=gnu crsD "$WORK/gnu-reference.a" "$WORK/$member" "$WORK/$pkg_id"
else
    "$AR" crsD "$WORK/gnu-reference.a" "$WORK/$member" "$WORK/$pkg_id"
fi
"$NM" --print-armap "$WORK/gnu-reference.a" > "$WORK/reference-map"
awk '$2 == "in"' "$WORK/gnu-map" > "$WORK/index.actual"
awk '$2 == "in"' "$WORK/reference-map" > "$WORK/index.expected"
cmp "$WORK/index.expected" "$WORK/index.actual"
answer=$(awk -v member="$member" '$2 == "in" && $3 == member && $1 ~ /answer$/ {print $1}' "$WORK/gnu-map")
base=$(awk -v member="$member" '$2 == "in" && $3 == member && $1 ~ /base$/ {print $1}' "$WORK/gnu-map")
[ -n "$answer" ] && [ -n "$base" ] || fail "missing GNU index entries"
if [ "$NL_HOST_OS" = linux ]; then
    PATH="$WORK/tools:$PATH" TYPELISP_WINDOWS_LIB="$WORK/tools/lib.exe" \
        build "$WORK/app" linux-x86_64
    expect_42 "$WORK/app/target/dev/owned_archive_consumer"
    cat > "$WORK/entry.s" <<EOF_ASM
.text
.globl _tl_start
_tl_start:
    call $answer
    addq $base(%rip), %rax
    leaq -40(%rax), %rdi
    movl \$60, %eax
    syscall
EOF_ASM
    "$COMPILER" assemble "$WORK/entry.s" -o "$WORK/entry.o"
    "$LD" -e _tl_start -o "$WORK/gnu-exe" "$WORK/entry.o" "$linux"
    expect_42 "$WORK/gnu-exe"
    if [ -n "$LD_LLD" ]; then
        "$LD_LLD" -e _tl_start -o "$WORK/llvm-exe" "$WORK/entry.o" "$linux"
        expect_42 "$WORK/llvm-exe"
    fi
else
    build "$WORK/app" windows-x86_64
    expect_42 "$WORK/app/target/dev/owned_archive_consumer.exe"
fi
if [ -n "$LLVM_AR" ] && [ -n "$LLVM_NM" ]; then
    [ "$("$LLVM_AR" t "$linux" | tr -d '\r')" = "$expected_members" ] || fail "LLVM ar did not list the long name and package id"
    "$LLVM_AR" p "$linux" "$member" > "$WORK/llvm-member.o"
    cmp "$WORK/linux-member.o" "$WORK/llvm-member.o"
    if [ "$NL_HOST_OS" = linux ]; then
        "$LLVM_AR" --format=gnu rcsD "$WORK/llvm-reference.a" "$WORK/$member" "$WORK/$pkg_id"
        "$LLVM_NM" --print-armap "$WORK/llvm-reference.a" > "$WORK/llvm-reference-map"
        awk '$2 == "in"' "$WORK/llvm-reference-map" > "$WORK/index.llvm"
        cmp "$WORK/index.expected" "$WORK/index.llvm"
    fi
    "$LLVM_NM" --print-armap "$linux" > "$WORK/llvm-map"
    grep -F "$answer in $member" "$WORK/llvm-map"
    grep -F "$base in $member" "$WORK/llvm-map"

    member="000_${name}_src_lib.obj"
    expected_win_members=$(printf '%s\n%s' "$member" "zzz_package_id_owned_5farchive_5fwith_5flong_5fmember_5fname.obj")
    [ "$("$LLVM_AR" t "$windows" | tr -d '\r')" = "$expected_win_members" ] || fail "LLVM ar did not list the long COFF name and package id"
    "$LLVM_NM" --print-armap "$windows" > "$WORK/coff-map"
    grep -F "$answer in $member" "$WORK/coff-map"
    grep -F "$base in $member" "$WORK/coff-map"
    if [ -n "$LLD_LINK" ]; then
        cat > "$WORK/coff-entry.s" <<EOF_ASM
.text
.globl archive_entry
archive_entry:
    subq \$40, %rsp
    call $answer
    addq $base(%rip), %rax
    subq \$40, %rax
    addq \$40, %rsp
    ret
EOF_ASM
        "$COMPILER" assemble "$WORK/coff-entry.s" -o "$WORK/coff-entry.obj" --target windows-x86_64
        MSYS2_ARG_CONV_EXCL='*' "$LLD_LINK" /nologo /nodefaultlib /entry:archive_entry /subsystem:console \
            "/out:$(to_windows_path "$WORK/consumer.exe")" \
            "$(to_windows_path "$WORK/coff-entry.obj")" "$(to_windows_path "$windows")"
        [ -s "$WORK/consumer.exe" ] || fail "LLD did not produce a PE consumer"
        if [ "$NL_HOST_OS" = windows ]; then
            expect_42 "$WORK/consumer.exe"
        fi
    fi
else
    echo "LLVM archive oracles unavailable"
fi

mkdir -p "$WORK/empty/src"
printf '%s\n' '(package (name "empty_archive") (version "1") (kind staticlib))' > "$WORK/empty/typelisp.pkg"
: > "$WORK/empty/src/lib.tl"
verify_no_exports() (
    target=$1 archive_tool=$2 symbol_tool=$3 archive=$4 extension=$5
    build_producer "$WORK/empty" "$target"
    [ "$("$archive_tool" t "$archive" | tr -d '\r')" = "000_empty_archive.$extension" ] ||
        fail "empty package should contain a single placeholder member ($target)"
    "$symbol_tool" --defined-only --extern-only --print-armap "$archive" > "$WORK/empty-symbols"
    awk 'NF > 1 { exit 1 }' "$WORK/empty-symbols" ||
        fail "empty package has an exported definition ($target)"
)
verify_no_exports linux-x86_64 "$AR" "$NM" "$WORK/empty/target/dev/libempty_archive.a" o
if [ -n "$LLVM_AR" ] && [ -n "$LLVM_NM" ]; then
    verify_no_exports windows-x86_64 "$LLVM_AR" "$LLVM_NM" "$WORK/empty/target/dev/empty_archive.lib" obj
fi

# The member's reference to its package build is found by its place, not by its
# text: a large `.bss` or a string that looks like it changes nothing.
LLVM_READOBJ=$(command -v llvm-readobj || :)
if [ -z "$LLVM_READOBJ" ] && [ -n "$LLVM_AR" ]; then
    for tool in "$(dirname -- "$LLVM_AR")/llvm-readobj" "$(dirname -- "$LLVM_AR")/llvm-readobj.exe"; do
        [ ! -x "$tool" ] || LLVM_READOBJ=$tool
    done
fi
coff_checksums() {
    "$LLVM_READOBJ" --symbols "$1" | tr -d '\r' |
        awk '$1 == "Name:" { name = $2 } $1 == "Checksum:" { print name, $2 }' | sort -u
}
verify_reference() (
    dir="$WORK/$1"
    mkdir -p "$dir/src"
    printf '(package (name "%s") (version "1") (kind "lib"))\n' "$1" > "$dir/typelisp.pkg"
    printf '%s\n' "$2" > "$dir/src/lib.tl"
    build_producer "$dir" linux-x86_64
    build_producer "$dir" windows-x86_64
    for archive in "$dir/target/dev/lib$1.a" "$dir/target/dev/$1.lib"; do
        [ "$(grep -aoE "__tl_pkg_build_$1_[0-9a-f]{16}" "$archive" | sort -u | wc -l)" -eq 1 ] ||
            fail "$archive does not name one package build"
    done
    if [ -z "$LLVM_READOBJ" ]; then
        echo "COFF checksum check of $1 skipped: no llvm-readobj"
        return 0
    fi
    "$LLVM_AR" p "$dir/target/dev/$1.lib" "000_$1_src_lib.obj" > "$dir/member.obj"
    symbol=$(grep -aoE "__tl_pkg_build_$1_[0-9a-f]{16}" "$dir/member.obj")
    printf '.section .drectve,"yn"\n.ascii " /INCLUDE:%s "\n' "$symbol" > "$dir/drectve.s"
    "$COMPILER" assemble "$dir/drectve.s" -o "$dir/drectve.obj" --target windows-x86_64
    coff_checksums "$dir/member.obj" > "$dir/checksums"
    coff_checksums "$dir/drectve.obj" | grep '^\.drectve ' > "$dir/expected"
    grep '^\.drectve ' "$dir/checksums" | cmp - "$dir/expected" ||
        fail "stale .drectve checksum in $1"
    if grep '^\.bss ' "$dir/checksums" | grep -vx '\.bss 0x0'; then
        fail ".bss has a checksum in $1"
    fi
)
verify_reference bsslarge '(define table : (Array i64 65536) (make-array i64 65536))
(define (get [i : i64]) : i64 (array-ref table i))'
verify_reference bsssmall '(define table : (Array i64 300) (make-array i64 300))
(define (get [i : i64]) : i64 (array-ref table i))'
verify_reference strs '(define (pending) : String "__tl_pkg_build_strs_................")'

# Change the object and export inventory without deleting the old generation.
{
    sed 's/(define base : i64 40)/(define base : i64 41)/' "$WORK/original/src/lib.tl"
    printf '%s\n' '(define (extra-export) : i64 7)'
} > "$WORK/lib/src/lib.tl"
verify_updated_producer() (
    target=$1 archive=$2 symbol_tool=$3
    cp "$archive" "$WORK/previous-archive"
    build_producer "$WORK/lib" "$target" > "$WORK/rebuild.log"
    grep -F 'Built ' "$WORK/rebuild.log" | grep -F "${archive##*/}"
    [ -s "$archive" ] || fail "build did not publish an archive ($target)"
    if cmp -s "$archive" "$WORK/previous-archive"; then
        fail "object and export edit left the old archive in place ($target)"
    fi
    if [ -n "$symbol_tool" ]; then
        "$symbol_tool" --print-armap "$archive" > "$WORK/rebuilt-symbols"
        grep -F 'extra_2dexport in ' "$WORK/rebuilt-symbols"
    fi
)
verify_updated_producer windows-x86_64 "$windows" "$LLVM_NM"
verify_updated_producer linux-x86_64 "$linux" "$NM"

echo "owned GNU and Microsoft archives reproduced with external tools excluded"

# Only the Linux CI gate exercises the sysroot publisher's directory exchange.
if [ "$NL_HOST_OS" != linux ] || [ "${1:-}" = --package-only ]; then
    exit 0
fi

# Every build must produce the same files.
# Concurrent writers share the destination but use private staging areas.
SYSROOT="$WORK/sysroot"
TRIPLE=x86_64-unknown-linux-gnu
PAIR="$SYSROOT/lib/$TRIPLE"
build_sysroot() {
    PATH="$WORK/tools:$PATH" TYPELISP_SYSROOT_NO_TLCI=1 \
        scripts/build-stdlib-sysroot.sh "$COMPILER" "$SYSROOT" --opt-level 0
}
build_sysroot > "$WORK/sysroot-serial.log" 2>&1 || {
    tail -n 40 "$WORK/sysroot-serial.log" >&2
    fail "serial sysroot production failed"
}
mkdir -p "$WORK/first"
cp "$PAIR"/*.tli "$PAIR"/*.a "$WORK/first/"
compare_sysroot() {
    for name in stdlib.tli libstdlib.a libstdlib-s.a stdlib-d.tli libstdlib-d.a; do
        cmp "$PAIR/$name" "$WORK/first/$name" || fail "published $name changed"
    done
}
build_sysroot > "$WORK/sysroot-parallel.log" 2>&1 &
first_publisher=$!
build_sysroot > "$WORK/sysroot-concurrent.log" 2>&1 &
second_publisher=$!
status=0
wait "$first_publisher" || status=$?
wait "$second_publisher" || status=$?
if [ "$status" -ne 0 ]; then
    tail -n 40 "$WORK/sysroot-parallel.log" "$WORK/sysroot-concurrent.log" >&2
    fail "concurrent sysroot publication failed"
fi
compare_sysroot

# The builder checks what MSVC's linker requires of the Windows members.
PATH="$WORK/tools:$PATH" TYPELISP_SYSROOT_NO_TLCI=1 scripts/build-stdlib-sysroot.sh \
    "$COMPILER" "$WORK/windows-sysroot" --target windows-x86_64 > "$WORK/sysroot-windows.log" 2>&1 || {
    tail -n 40 "$WORK/sysroot-windows.log" >&2
    fail "Windows sysroot production failed"
}

# Advertise exchange support while rejecting the operation on this filesystem.
# Also exercise a persistent failure at the last portable destination, and
# keep that build's staged files: they are the -O2 sysroot.
REAL_MV=$(command -v mv)
SPEED="$WORK/speed"
mkdir -p "$SPEED/main" "$SPEED/size"
export REAL_MV PAIR SPEED
cat > "$WORK/tools/mv" <<'EOF_MV'
#!/bin/sh
set -eu
if [ "$1" = --help ]; then
    echo '  --exchange'
    exit 0
fi
if [ "$1" = --no-copy ] && [ "$2" = --exchange ]; then
    echo 'injected unsupported directory exchange' >&2
    exit 96
fi
if [ -n "${FAIL_ARCHIVE_RENAME:-}" ] &&
    [ "$#" -eq 4 ] && [ "$1" = -f ] && [ "$4" = "$PAIR/$FAIL_ARCHIVE_RENAME" ]; then
    case "$3" in
        */.stage.*/lib/*/libstdlib-s.a)
            cp "$PAIR/stdlib.tli" "$PAIR/libstdlib.a" "$3" "$SPEED"
            # Distinguish the first replacement from the previous generation
            # even when both builds would produce the same interface bytes.
            printf 'injected during publication\n' >> "$PAIR/stdlib.tli"
            ;;
        */.stage.*/lib/*/libstdlib-d.a)
            printf 'injected during publication\n' >> "$PAIR/stdlib-d.tli"
            ;;
    esac
    echo 'injected archive publication failure' >&2
    exit 97
fi
exec "$REAL_MV" "$@"
EOF_MV
chmod +x "$WORK/tools/mv"
for archive in libstdlib-s.a libstdlib-d.a; do
    if FAIL_ARCHIVE_RENAME="$archive" PATH="$WORK/tools:$PATH" TYPELISP_SYSROOT_NO_TLCI=1 \
        scripts/build-stdlib-sysroot.sh "$COMPILER" "$SYSROOT" --opt-level 2 \
        > "$WORK/sysroot-failed.log" 2>&1; then
        fail "sysroot unexpectedly published after an injected rename failure"
    fi
    grep -F 'injected archive publication failure' "$WORK/sysroot-failed.log"
    if grep -F 'rollback failed' "$WORK/sysroot-failed.log"; then
        fail "rollback attempted to rename the untouched archive"
    fi
    compare_sysroot
    [ ! -e "$SYSROOT/lib/.$TRIPLE.publish/lock" ] || fail "failed publication retained its lock"
done

# One interface serves every archive: it does not depend on the opt level, and
# the -Os archive defines the same symbols as the -O2 one. Abort helpers are
# not part of it: each object has its own copy of those its code reaches.
cmp "$SPEED/stdlib.tli" "$WORK/first/stdlib.tli"
for archive in "$SPEED/libstdlib.a" "$SPEED/libstdlib-s.a"; do
    "$NM" --defined-only --extern-only "$archive" |
        awk 'NF == 3 && $3 !~ /^tl_(abort_(thunk|lookup)|site_)/ { print $2, $3 }' | LC_ALL=C sort > "$archive.symbols"
done
[ -s "$SPEED/libstdlib.a.symbols" ] || fail "sysroot archive has no exports"
cmp "$SPEED/libstdlib.a.symbols" "$SPEED/libstdlib-s.a.symbols"
# Crypto code is the same object in both. Other modules are smaller at -Os.
(cd "$SPEED/main" && "$AR" x ../libstdlib.a)
(cd "$SPEED/size" && "$AR" x ../libstdlib-s.a)
crypto=0
for object in "$SPEED"/main/*-stdlib_crypto_*.o; do
    cmp "$object" "$SPEED/size/${object##*/}"
    crypto=$((crypto + 1))
done
[ "$crypto" -gt 1 ] || fail "sysroot archive has no crypto members"
[ "$(wc -c < "$SPEED/libstdlib-s.a")" -lt "$(wc -c < "$SPEED/libstdlib.a")" ] ||
    fail "the -Os sysroot archive is not smaller"
build_sysroot > "$WORK/sysroot-retry.log" 2>&1 || {
    tail -n 40 "$WORK/sysroot-retry.log" >&2
    fail "sysroot publication retry failed"
}
grep -F 'injected unsupported directory exchange' "$WORK/sysroot-retry.log"
compare_sysroot
[ ! -e "$SYSROOT/lib/.$TRIPLE.publish/lock" ] || fail "publication retry retained its lock"
echo "sysroot reproduced across worker counts, survived failed publication and retried through portable publication"
