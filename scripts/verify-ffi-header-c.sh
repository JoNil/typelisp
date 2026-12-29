#!/usr/bin/env sh
# verify-ffi-header-c.sh - the committed C header goldens are exactly what
# `typelisp header` renders, and they compile as strict C11 and C++11.
#
# For each tests/integration/ffi_header_<case>.tl fixture, whose golden header
# and C driver live in benchmarks/ffi_header_<case>/ (C sources are only
# allowed there):
#   1. regenerate the header and the canonical ABI table for linux-x86_64 and
#      windows-x86_64 and diff them with the committed goldens. The Windows
#      header must equal the Linux golden except for its target ABI line;
#   2. compile the golden header and the fixture's C driver with -std=c11
#      -Wall -Wextra -Werror -pedantic (the header carries a static assertion
#      per struct size, alignment and field offset in both dialects); when
#      `c++` exists, include the header from a C++11 translation unit too.
# Step 1 never depends on a C compiler. A missing `cc` fails the gate; a
# missing `c++` is reported as such, never as a pass of that step.
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
COMPILER=${TYPELISP_BIN:-${1:-}}
[ -n "$COMPILER" ] || {
    echo "verify-ffi-header-c: set TYPELISP_BIN or pass the compiler path" >&2
    exit 2
}
WORK="$ROOT/target/verify-ffi-header-c"
rm -rf "$WORK"
mkdir -p "$WORK"
FIXTURES=tests/integration/ffi_header_
LINUX_LINE='linux-x86_64 (System V AMD64 psABI, LP64)'
WINDOWS_LINE='windows-x86_64 (Microsoft x64, LLP64)'
failures=0

fail() {
    echo "FAIL: $*" >&2
    failures=$((failures + 1))
}

CASES='basic
opaque
byvalue'

while IFS= read -r case; do
    [ -n "$case" ] || continue
    golden="benchmarks/ffi_header_$case/ffi_header_$case.h"
    for target in linux-x86_64 windows-x86_64; do
        out="$WORK/$case.$target.h"
        abi="$WORK/$case.$target.abi"
        if ! "$COMPILER" header "${FIXTURES}$case.tl" \
            --target "$target" --out "$out" > "$WORK/$case.$target.log" 2>&1; then
            fail "$case/$target: typelisp header failed"
            cat "$WORK/$case.$target.log" >&2
            continue
        fi
        if ! "$COMPILER" header "${FIXTURES}$case.tl" \
            --target "$target" --emit-abi --out "$abi" >> "$WORK/$case.$target.log" 2>&1; then
            fail "$case/$target: typelisp header --emit-abi failed"
            cat "$WORK/$case.$target.log" >&2
            continue
        fi
        if [ "$target" = windows-x86_64 ]; then
            grep -qxF " * Target ABI: $WINDOWS_LINE" "$out" ||
                fail "$case/$target: missing the Windows target ABI line"
            sed "s| \\* Target ABI: $WINDOWS_LINE| * Target ABI: $LINUX_LINE|" "$out" > "$out.normalized"
            out="$out.normalized"
        fi
        if ! cmp -s "$golden" "$out"; then
            fail "$case/$target: rendered header differs from $golden"
            diff -u "$golden" "$out" >&2 || true
        fi
        if ! cmp -s "${FIXTURES}$case.$target.abi" "$abi"; then
            fail "$case/$target: ABI table differs from ${FIXTURES}$case.$target.abi"
            diff -u "${FIXTURES}$case.$target.abi" "$abi" >&2 || true
        fi
    done
done <<CASES_EOF
$CASES
CASES_EOF

# #8737: an (:opaque) aggregate is only ever forward-declared.
grep -qxF 'typedef struct Session Session;' "benchmarks/ffi_header_opaque/ffi_header_opaque.h" ||
    fail "opaque: missing the Session forward declaration"
if grep -q 'struct Session {' "benchmarks/ffi_header_opaque/ffi_header_opaque.h"; then
    fail "opaque: the header defines the opaque Session"
fi

if command -v cc > /dev/null 2>&1; then
    for case in basic opaque byvalue; do
        if ! cc -std=c11 -Wall -Wextra -Werror -pedantic \
            -c "benchmarks/ffi_header_$case/baseline.c" -o "$WORK/$case.driver.o" \
            > "$WORK/$case.cc.log" 2>&1; then
            fail "$case: the C11 driver does not compile against the golden header"
            cat "$WORK/$case.cc.log" >&2
        fi
    done
    echo "cc: strict C11 consumers compiled"
else
    fail "cc unavailable: the strict C11 consumer compile cannot run"
fi

if command -v c++ > /dev/null 2>&1; then
    for case in basic opaque byvalue; do
        printf '#include "ffi_header_%s.h"\nint main() { return 0; }\n' "$case" > "$WORK/$case.cpp"
        if ! c++ -std=c++11 -Wall -Wextra -Werror -pedantic -I "benchmarks/ffi_header_$case" \
            -fsyntax-only "$WORK/$case.cpp" > "$WORK/$case.cxx.log" 2>&1; then
            fail "$case: the golden header does not compile as C++11"
            cat "$WORK/$case.cxx.log" >&2
        fi
    done
    echo "c++: C++11 consumers compiled"
else
    echo "c++ unavailable: C++11 consumer compile not run"
fi

# #7400: build a real staticlib package with (:c-export ...) calling private
# helpers and an allocating stdlib helper (plus an unexported :export-symbol),
# compile a strict C11 consumer against the emitted <pkg>.h, link <pkg>.a first
# with libstdlib.a / -Os libstdlib-s.a on both prebuilt and --no-prebuilt-stdlib
# routes, run it, and check Win64 cross-target header + manifest emission.
PKG_DIR="$WORK/cabi_pkg"
mkdir -p "$PKG_DIR/src"
cat > "$PKG_DIR/typelisp.pkg" <<'PKG_EOF'
(package (name "cabi_pkg") (version "0.1.0") (kind staticlib))
PKG_EOF
cat > "$PKG_DIR/src/lib.tl" <<'LIB_EOF'
(import stdlib.str_cat as sc)
(import stdlib.string)

(defstruct Vec2 (:repr c) (x i32) (y i32))

(define (private-scale [v : Vec2] [k : i32]) : i32
  (+ (* v.x k) v.y))

(define (private-alloc-len [n : i64]) : i32
  (cast (string.string-length (& (sc.str-cat "val=" (string.int->string n)))) : i32))

(define (internal-raw [x : i32])
  (:export-symbol "cabi_pkg_internal_raw") : i32
  (+ x 99))

(define (public-eval [v : Vec2] [k : i32] [n : i64])
  (:c-export "cabi_pkg_eval") : i32
  (+ (private-scale v k) (private-alloc-len n)))
LIB_EOF

cat > "$WORK/cabi_consumer.c" <<'C_EOF'
#include "cabi_pkg.h"
int main(void) {
    Vec2 v = { 10, 5 };
    int32_t r = cabi_pkg_eval(v, 3, 12345);
    /* 10*3 + 5 = 35; strlen("val=12345") = 9; total = 44 */
    return r == 44 ? 0 : 1;
}
C_EOF

SYSROOT_DIR=$(dirname "$COMPILER")
[ -d "$SYSROOT_DIR/lib/x86_64-unknown-linux-gnu" ] || SYSROOT_DIR="$SYSROOT_DIR/.."

if command -v cc > /dev/null 2>&1; then
    for route in prebuilt source; do
        for opt in 0 s; do
            extra_flags=""
            [ "$route" = source ] && extra_flags="--no-prebuilt-stdlib"
            stdlib_lib="libstdlib.a"
            [ "$opt" = s ] && stdlib_lib="libstdlib-s.a"
            stdlib_path="$SYSROOT_DIR/lib/x86_64-unknown-linux-gnu/$stdlib_lib"
            rm -rf "$PKG_DIR/target"
            if ! "$COMPILER" build --manifest-path "$PKG_DIR/typelisp.pkg" \
                --target linux-x86_64 --opt-level "$opt" $extra_flags \
                > "$WORK/cabi.$route.$opt.log" 2>&1; then
                fail "staticlib $route -O$opt build failed"
                cat "$WORK/cabi.$route.$opt.log" >&2
                continue
            fi
            hdr="$PKG_DIR/target/dev/cabi_pkg.h"
            man="$PKG_DIR/target/dev/cabi_pkg.c-abi-manifest"
            arc="$PKG_DIR/target/dev/libcabi_pkg.a"
            [ -s "$hdr" ] || fail "staticlib $route -O$opt missing cabi_pkg.h"
            [ -s "$man" ] || fail "staticlib $route -O$opt missing cabi_pkg.c-abi-manifest"
            if grep -q "cabi_pkg_internal_raw" "$hdr" "$man"; then
                fail "staticlib $route -O$opt leaked :export-symbol into header/manifest"
            fi
            link_libs="$arc"
            if [ -f "$stdlib_path" ]; then
                link_libs="$arc $stdlib_path"
            fi
            if ! cc -std=c11 -Wall -Wextra -Werror -no-pie \
                -I "$PKG_DIR/target/dev" "$WORK/cabi_consumer.c" \
                $link_libs -o "$WORK/cabi_consumer.$route.$opt" \
                > "$WORK/cabi.$route.$opt.cc.log" 2>&1; then
                fail "staticlib $route -O$opt C11 consumer link failed"
                cat "$WORK/cabi.$route.$opt.cc.log" >&2
                continue
            fi
            if ! "$WORK/cabi_consumer.$route.$opt"; then
                fail "staticlib $route -O$opt C11 consumer returned nonzero"
            fi
        done
    done
    echo "staticlib: C11 consumers linked and ran (prebuilt + source, -O0 + -Os)"
fi

# Win64 cross-target staticlib build emits <pkg>.lib + <pkg>.h + <pkg>.c-abi-manifest.
rm -rf "$PKG_DIR/target"
if ! "$COMPILER" build --manifest-path "$PKG_DIR/typelisp.pkg" \
    --target windows-x86_64 --opt-level 0 \
    > "$WORK/cabi.win64.log" 2>&1; then
    fail "staticlib win64 cross-build failed"
    cat "$WORK/cabi.win64.log" >&2
else
    grep -qxF " * Target ABI: $WINDOWS_LINE" "$PKG_DIR/target/dev/cabi_pkg.h" ||
        fail "staticlib win64 header missing Windows Target ABI line"
    grep -qxF "target windows-x86_64" "$PKG_DIR/target/dev/cabi_pkg.c-abi-manifest" ||
        fail "staticlib win64 manifest missing windows-x86_64 target"
    grep -q "^archive cabi_pkg\.lib " "$PKG_DIR/target/dev/cabi_pkg.c-abi-manifest" ||
        fail "staticlib win64 manifest missing cabi_pkg.lib archive binding"
    echo "staticlib: win64 cross-build emitted header and manifest"
fi

if [ "$failures" -ne 0 ]; then
    echo "verify-ffi-header-c: $failures failure(s)" >&2
    exit 1
fi
echo "verify-ffi-header-c: header goldens match and compile"
