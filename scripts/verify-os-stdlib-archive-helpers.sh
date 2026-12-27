#!/usr/bin/env sh
set -eu

# Regression checks for #12682:
# - lib-linux-entry.sh selects libstdlib-s.a for s/-Os and libstdlib.a
#   otherwise on both Linux and Windows triples, keeps cache keys separated,
#   never falls back from an explicit TYPELISP_SYSROOT, and fails loudly when
#   a required archive is missing.
# - lib-native-link.sh selects libstdlib-s.a for s/-Os and libstdlib.a
#   otherwise, forwards the opt level through link/assemble helpers, and fails
#   loudly when a required archive is missing.
# - On Linux, codegen-cases-runner selects libstdlib-s.a for `opt s` / `-Os`
#   in `do link-run` and `cc_link_static`, passes with a size-only sysroot,
#   and fails loudly when libstdlib-s.a is missing (even when libstdlib.a
#   exists).

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-native-link.sh"

WORK_BASE=${1:-"$ROOT/target/exp/c460-os-stdlib-archive-helpers"}
mkdir -p "$WORK_BASE"
WORK=$(mktemp -d "$WORK_BASE/run.XXXXXX")
trap 'rm -rf "$WORK"' EXIT

fail_check() {
    echo "FAIL: $*" >&2
    exit 1
}

assert_eq() {
    _got=$1
    _want=$2
    _label=$3
    [ "$_got" = "$_want" ] || fail_check "$_label: got '$_got', want '$_want'"
}

assert_empty() {
    _got=$1
    _label=$2
    [ -z "$_got" ] || fail_check "$_label: expected empty, got '$_got'"
}

assert_missing_error() {
    _want_name=$1
    _label=$2
    shift 2
    _err="$WORK/missing.err"
    _out="$WORK/missing.out"
    set +e
    "$@" > "$_out" 2> "$_err"
    _rc=$?
    set -e
    [ "$_rc" -ne 0 ] || fail_check "$_label: expected failure, got exit 0 (out='$(cat "$_out")')"
    assert_empty "$(cat "$_out")" "$_label stdout"
    grep -Fq "$_want_name" "$_err" ||
        fail_check "$_label: stderr missing '$_want_name': $(cat "$_err")"
}

# Build synthetic sysroot layouts for both triples.
LINUX_TRIPLE=x86_64-unknown-linux-gnu
WIN_TRIPLE=x86_64-pc-windows-msvc

make_sysroot() {
    _root=$1
    _mode=$2
    for _t in "$LINUX_TRIPLE" "$WIN_TRIPLE"; do
        mkdir -p "$_root/lib/$_t"
        printf 'tli\n' > "$_root/lib/$_t/stdlib.tli"
        case "$_mode" in
            both)
                printf 'speed\n' > "$_root/lib/$_t/libstdlib.a"
                printf 'size\n' > "$_root/lib/$_t/libstdlib-s.a"
                ;;
            only-size)
                printf 'size\n' > "$_root/lib/$_t/libstdlib-s.a"
                ;;
            only-speed)
                printf 'speed\n' > "$_root/lib/$_t/libstdlib.a"
                ;;
        esac
    done
}

SYS_BOTH="$WORK/sys-both"
SYS_SIZE="$WORK/sys-size"
SYS_SPEED="$WORK/sys-speed"
SYS_NONE_DIR="$WORK/sys-empty"
make_sysroot "$SYS_BOTH" both
make_sysroot "$SYS_SIZE" only-size
make_sysroot "$SYS_SPEED" only-speed
mkdir -p "$SYS_NONE_DIR"

COMPILER_BOTH="$SYS_BOTH/fake-typelisp"
COMPILER_SPEED="$SYS_SPEED/fake-typelisp"
COMPILER_NO_SYS="$SYS_NONE_DIR/fake-typelisp"
printf '#!/usr/bin/env sh\nexit 0\n' > "$COMPILER_BOTH"
cp "$COMPILER_BOTH" "$COMPILER_SPEED"
cp "$COMPILER_BOTH" "$COMPILER_NO_SYS"
chmod +x "$COMPILER_BOTH" "$COMPILER_SPEED" "$COMPILER_NO_SYS"

ASM_NEEDS="$WORK/needs.s"
ASM_SOURCE="$WORK/source.s"
cat > "$ASM_NEEDS" <<'EOF'
.extern tl_oom_abort
_tl_start:
    call tl_oom_abort
EOF
cat > "$ASM_SOURCE" <<'EOF'
_tl_start:
    ret
tl_oom_abort:
    ret
EOF

# 1. lib-linux-entry.sh: both triples, cache separation, explicit sysroot, errors.
(
    export TYPELISP_SYSROOT="$SYS_BOTH"
    # Alternate s/-Os and non-s repeatedly in the same shell to exercise cache keys.
    for _triple_fn in "linux_stdlib_archive_for_asm:$LINUX_TRIPLE" "windows_stdlib_archive_for_asm:$WIN_TRIPLE"; do
        _fn=${_triple_fn%:*}
        _triple=${_triple_fn#*:}
        _want_speed="$SYS_BOTH/lib/$_triple/libstdlib.a"
        _want_size="$SYS_BOTH/lib/$_triple/libstdlib-s.a"

        assert_eq "$("$_fn" "$ASM_NEEDS" "$COMPILER_BOTH")" "$_want_speed" "$_fn default"
        assert_eq "$("$_fn" "$ASM_NEEDS" "$COMPILER_BOTH" s)" "$_want_size" "$_fn s"
        assert_eq "$("$_fn" "$ASM_NEEDS" "$COMPILER_BOTH" 2)" "$_want_speed" "$_fn 2"
        assert_eq "$("$_fn" "$ASM_NEEDS" "$COMPILER_BOTH" -Os)" "$_want_size" "$_fn -Os"
        assert_eq "$("$_fn" "$ASM_NEEDS" "$COMPILER_BOTH" 0)" "$_want_speed" "$_fn 0"
        assert_eq "$("$_fn" "$ASM_NEEDS" "$COMPILER_BOTH" 1)" "$_want_speed" "$_fn 1"

        # Same-shell (non-subshell) cache checks via stdlib_archive_resolve_triple.
        stdlib_archive_resolve_triple "$_triple" "$COMPILER_BOTH" ""
        assert_eq "$STDLIB_ARCHIVE_PATH" "$_want_speed" "cache default $_triple"
        stdlib_archive_resolve_triple "$_triple" "$COMPILER_BOTH" s
        assert_eq "$STDLIB_ARCHIVE_PATH" "$_want_size" "cache s $_triple"
        stdlib_archive_resolve_triple "$_triple" "$COMPILER_BOTH" 2
        assert_eq "$STDLIB_ARCHIVE_PATH" "$_want_speed" "cache 2 after s $_triple"
        stdlib_archive_resolve_triple "$_triple" "$COMPILER_BOTH" -Os
        assert_eq "$STDLIB_ARCHIVE_PATH" "$_want_size" "cache -Os after 2 $_triple"
    done

    # size-only explicit sysroot (even when COMPILER has both archives).
    export TYPELISP_SYSROOT="$SYS_SIZE"
    assert_eq "$(linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" s)" \
        "$SYS_SIZE/lib/$LINUX_TRIPLE/libstdlib-s.a" "linux size-only s"
    assert_eq "$(linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" -Os)" \
        "$SYS_SIZE/lib/$LINUX_TRIPLE/libstdlib-s.a" "linux size-only -Os"
    assert_eq "$(windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" s)" \
        "$SYS_SIZE/lib/$WIN_TRIPLE/libstdlib-s.a" "windows size-only s"
    assert_eq "$(windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" -Os)" \
        "$SYS_SIZE/lib/$WIN_TRIPLE/libstdlib-s.a" "windows size-only -Os"
    assert_missing_error "libstdlib.a" "linux size-only default missing" \
        linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" 2
    assert_missing_error "libstdlib.a" "windows size-only default missing" \
        windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" 2

    # speed-only explicit sysroot must NOT fall back to COMPILER's libstdlib-s.a.
    export TYPELISP_SYSROOT="$SYS_SPEED"
    assert_eq "$(linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" 2)" \
        "$SYS_SPEED/lib/$LINUX_TRIPLE/libstdlib.a" "linux speed-only 2"
    assert_eq "$(windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" 2)" \
        "$SYS_SPEED/lib/$WIN_TRIPLE/libstdlib.a" "windows speed-only 2"
    assert_missing_error "libstdlib-s.a" "linux speed-only s missing" \
        linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" s
    assert_missing_error "libstdlib-s.a" "linux speed-only -Os missing" \
        linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" -Os
    assert_missing_error "libstdlib-s.a" "windows speed-only s missing" \
        windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" s
    assert_missing_error "libstdlib-s.a" "windows speed-only -Os missing" \
        windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" -Os

    # Source prelude needs no archive, even if the requested archive is absent.
    assert_empty "$(linux_stdlib_archive_for_asm "$ASM_SOURCE" "$COMPILER_BOTH" s)" \
        "linux source prelude no archive"
    assert_empty "$(windows_stdlib_archive_for_asm "$ASM_SOURCE" "$COMPILER_BOTH" s)" \
        "windows source prelude no archive"

    # TYPELISP_SYSROOT=none disables archive lookup.
    export TYPELISP_SYSROOT=none
    assert_empty "$(linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" s)" \
        "linux sysroot=none"
    assert_empty "$(windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" s)" \
        "windows sysroot=none"

    # Unset TYPELISP_SYSROOT uses compiler dir and fails loudly if -Os archive is missing.
    unset TYPELISP_SYSROOT
    assert_eq "$(linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" s)" \
        "$SYS_BOTH/lib/$LINUX_TRIPLE/libstdlib-s.a" "linux compiler-dir s"
    assert_eq "$(windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" -Os)" \
        "$SYS_BOTH/lib/$WIN_TRIPLE/libstdlib-s.a" "windows compiler-dir -Os"
    assert_missing_error "libstdlib-s.a" "linux compiler-dir speed-only s missing" \
        linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_SPEED" s
    assert_missing_error "libstdlib-s.a" "windows compiler-dir speed-only -Os missing" \
        windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_SPEED" -Os
    # No sysroot at all beside compiler: empty with exit 0.
    assert_empty "$(linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_NO_SYS" s)" \
        "linux no sysroot"

    # Same-shell helper calls must not clobber a caller's `opt` variable.
    export TYPELISP_SYSROOT="$SYS_BOTH"
    opt=caller-opt
    stdlib_archive_name_for_opt s
    assert_eq "$opt" "caller-opt" "stdlib_archive_name_for_opt preserves caller opt"
    stdlib_archive_resolve_triple "$LINUX_TRIPLE" "$COMPILER_BOTH" s
    assert_eq "$opt" "caller-opt" "stdlib_archive_resolve_triple preserves caller opt"
    stdlib_archive_for_asm_triple "$ASM_NEEDS" "$LINUX_TRIPLE" "$COMPILER_BOTH" s >/dev/null
    assert_eq "$opt" "caller-opt" "stdlib_archive_for_asm_triple preserves caller opt"
    linux_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" s >/dev/null
    assert_eq "$opt" "caller-opt" "linux_stdlib_archive_for_asm preserves caller opt"
    windows_stdlib_archive_for_asm "$ASM_NEEDS" "$COMPILER_BOTH" -Os >/dev/null
    assert_eq "$opt" "caller-opt" "windows_stdlib_archive_for_asm preserves caller opt"
)

# 2. lib-native-link.sh: Linux and Windows triples, errors, helper forwarding.
(
    for _os_triple in "linux:$LINUX_TRIPLE" "windows:$WIN_TRIPLE"; do
        NL_HOST_OS=${_os_triple%:*}
        _triple=${_os_triple#*:}
        COMPILER=$COMPILER_BOTH

        export TYPELISP_SYSROOT="$SYS_BOTH"
        assert_eq "$(native_link_find_stdlib_archive "$ASM_NEEDS")" \
            "$SYS_BOTH/lib/$_triple/libstdlib.a" "native_link default $NL_HOST_OS"
        assert_eq "$(native_link_find_stdlib_archive "$ASM_NEEDS" 2)" \
            "$SYS_BOTH/lib/$_triple/libstdlib.a" "native_link 2 $NL_HOST_OS"
        assert_eq "$(native_link_find_stdlib_archive "$ASM_NEEDS" s)" \
            "$SYS_BOTH/lib/$_triple/libstdlib-s.a" "native_link s $NL_HOST_OS"
        assert_eq "$(native_link_find_stdlib_archive "$ASM_NEEDS" -Os)" \
            "$SYS_BOTH/lib/$_triple/libstdlib-s.a" "native_link -Os $NL_HOST_OS"

        export TYPELISP_SYSROOT="$SYS_SIZE"
        assert_eq "$(native_link_find_stdlib_archive "$ASM_NEEDS" s)" \
            "$SYS_SIZE/lib/$_triple/libstdlib-s.a" "native_link size-only s $NL_HOST_OS"
        assert_missing_error "libstdlib.a" "native_link size-only 2 missing $NL_HOST_OS" \
            native_link_find_stdlib_archive "$ASM_NEEDS" 2

        export TYPELISP_SYSROOT="$SYS_SPEED"
        assert_eq "$(native_link_find_stdlib_archive "$ASM_NEEDS" 2)" \
            "$SYS_SPEED/lib/$_triple/libstdlib.a" "native_link speed-only 2 $NL_HOST_OS"
        assert_missing_error "libstdlib-s.a" "native_link speed-only s missing $NL_HOST_OS" \
            native_link_find_stdlib_archive "$ASM_NEEDS" s
        assert_missing_error "libstdlib-s.a" "native_link speed-only -Os missing $NL_HOST_OS" \
            native_link_find_stdlib_archive "$ASM_NEEDS" -Os

        export TYPELISP_SYSROOT=none
        assert_empty "$(native_link_find_stdlib_archive "$ASM_NEEDS" s)" \
            "native_link sysroot=none $NL_HOST_OS"
        unset TYPELISP_SYSROOT
        assert_eq "$(TYPELISP_NATIVE_LINK_STDLIB_ARCHIVE="$SYS_BOTH/lib/$_triple/libstdlib-s.a" \
            native_link_find_stdlib_archive "$ASM_SOURCE" 2)" \
            "$SYS_BOTH/lib/$_triple/libstdlib-s.a" "native_link explicit override $NL_HOST_OS"
    done

    # Verify assemble_and_link and link_compiler_output forward opt level and
    # stop on missing archive even when errexit is disabled.
    TRACE="$WORK/link-trace.txt"
    as() { :; }
    ld() { printf 'ld:%s\n' "$*" >> "$TRACE"; }
    NL_HOST_OS=linux
    COMPILER=$COMPILER_BOTH
    export TYPELISP_SYSROOT="$SYS_SIZE"
    : > "$TRACE"
    assemble_and_link "$COMPILER_BOTH" test-s "$ASM_NEEDS" "$WORK/out.o" "$WORK/out" s
    grep -Fq "$SYS_SIZE/lib/$LINUX_TRIPLE/libstdlib-s.a" "$TRACE" ||
        fail_check "assemble_and_link linux s did not pass libstdlib-s.a: $(cat "$TRACE")"

    export TYPELISP_SYSROOT="$SYS_SPEED"
    : > "$TRACE"
    set +e
    link_compiler_output test-missing "$ASM_NEEDS" "$WORK/out.o" "$WORK/out" -Os > "$WORK/lco.out" 2> "$WORK/lco.err"
    _lco_rc=$?
    set -e
    [ "$_lco_rc" -ne 0 ] || fail_check "link_compiler_output linux -Os missing archive should fail"
    [ ! -s "$TRACE" ] || fail_check "link_compiler_output invoked ld despite missing archive"
    grep -Fq "libstdlib-s.a" "$WORK/lco.err" ||
        fail_check "link_compiler_output stderr missing libstdlib-s.a: $(cat "$WORK/lco.err")"

    # Same-shell native-link helper calls must not clobber a caller's `opt` variable.
    export TYPELISP_SYSROOT="$SYS_BOTH"
    opt=caller-opt
    native_link_resolve_stdlib_archive s >/dev/null
    assert_eq "$opt" "caller-opt" "native_link_resolve_stdlib_archive preserves caller opt"
    native_link_find_stdlib_archive "$ASM_NEEDS" s >/dev/null
    assert_eq "$opt" "caller-opt" "native_link_find_stdlib_archive preserves caller opt"
    assemble_and_link "$COMPILER_BOTH" test-opt "$ASM_NEEDS" "$WORK/out.o" "$WORK/out"
    assert_eq "$opt" "caller-opt" "assemble_and_link (default opt) preserves caller opt"
    assemble_and_link "$COMPILER_BOTH" test-opt-s "$ASM_NEEDS" "$WORK/out.o" "$WORK/out" s
    assert_eq "$opt" "caller-opt" "assemble_and_link (opt s) preserves caller opt"
    link_compiler_output test-opt-lco "$ASM_NEEDS" "$WORK/out.o" "$WORK/out" -Os
    assert_eq "$opt" "caller-opt" "link_compiler_output preserves caller opt"
    assemble_compiler_output_and_link "$COMPILER_BOTH" test-opt-acol "$ASM_NEEDS" "$WORK/out.o" "$WORK/out" s
    assert_eq "$opt" "caller-opt" "assemble_compiler_output_and_link preserves caller opt"
)

# 3. Linux codegen-cases-runner: `opt s` + `do link-run`, `args -Os`, `cc_link_static`.
if [ "$(uname -s)" = Linux ]; then
    gate_compiler
    gate_compiler_absolute
    gate_require_compiler

    _cdir=$(dirname -- "$COMPILER")
    [ -f "$_cdir/lib/$LINUX_TRIPLE/stdlib.tli" ] &&
        [ -f "$_cdir/lib/$LINUX_TRIPLE/libstdlib-s.a" ] &&
        [ -f "$_cdir/lib/$LINUX_TRIPLE/libstdlib.a" ] ||
        fail_check "expected prebuilt Linux sysroot beside $COMPILER"

    REAL_SIZE="$WORK/real-size"
    REAL_SPEED="$WORK/real-speed"
    mkdir -p "$REAL_SIZE/lib/$LINUX_TRIPLE" "$REAL_SPEED/lib/$LINUX_TRIPLE"
    cp "$_cdir/lib/$LINUX_TRIPLE/stdlib.tli" "$REAL_SIZE/lib/$LINUX_TRIPLE/stdlib.tli"
    cp "$_cdir/lib/$LINUX_TRIPLE/libstdlib-s.a" "$REAL_SIZE/lib/$LINUX_TRIPLE/libstdlib-s.a"
    cp "$_cdir/lib/$LINUX_TRIPLE/stdlib.tli" "$REAL_SPEED/lib/$LINUX_TRIPLE/stdlib.tli"
    cp "$_cdir/lib/$LINUX_TRIPLE/libstdlib.a" "$REAL_SPEED/lib/$LINUX_TRIPLE/libstdlib.a"

    cat > "$WORK/prog.tl" <<'EOF'
(import stdlib.str_cat)
(import stdlib.string)
(define (main) : i64
  (let [s : String (str_cat.str-cat "ok" "!")]
    (+ 39 (string.string-length (& s)))))
EOF

    cat > "$WORK/link-run-opt-s.cases" <<EOF
do link-run
target -
opt s
case c460-link-run-opt-s
source $WORK/prog.tl
exit 42
EOF
    CODEGEN_CASES_WORKDIR="$WORK/cc-opt-s" \
        TYPELISP_SYSROOT="$REAL_SIZE" \
        sh "$ROOT/scripts/verify-codegen-cases.sh" "$WORK/link-run-opt-s.cases" \
        > "$WORK/cc-opt-s.out" 2> "$WORK/cc-opt-s.err" || {
        cat "$WORK/cc-opt-s.out" "$WORK/cc-opt-s.err" >&2
        fail_check "codegen-cases-runner opt s + do link-run failed with size-only sysroot"
    }

    cat > "$WORK/link-run-args-os.cases" <<EOF
do link-run
target -
opt -
args -Os
case c460-link-run-args-os
source $WORK/prog.tl
exit 42
EOF
    CODEGEN_CASES_WORKDIR="$WORK/cc-args-os" \
        TYPELISP_SYSROOT="$REAL_SIZE" \
        sh "$ROOT/scripts/verify-codegen-cases.sh" "$WORK/link-run-args-os.cases" \
        > "$WORK/cc-args-os.out" 2> "$WORK/cc-args-os.err" || {
        cat "$WORK/cc-args-os.out" "$WORK/cc-args-os.err" >&2
        fail_check "codegen-cases-runner args -Os + do link-run failed with size-only sysroot"
    }

    cat > "$WORK/link-run-args-o2.cases" <<EOF
do link-run
target -
opt -
args --opt-level 2
case c460-link-run-args-o2
source $WORK/prog.tl
exit 42
EOF
    CODEGEN_CASES_WORKDIR="$WORK/cc-args-o2" \
        TYPELISP_SYSROOT="$REAL_SPEED" \
        sh "$ROOT/scripts/verify-codegen-cases.sh" "$WORK/link-run-args-o2.cases" \
        > "$WORK/cc-args-o2.out" 2> "$WORK/cc-args-o2.err" || {
        cat "$WORK/cc-args-o2.out" "$WORK/cc-args-o2.err" >&2
        fail_check "codegen-cases-runner args --opt-level 2 failed with speed-only sysroot"
    }

    # Verify codegen-cases-runner fails loudly when libstdlib-s.a is missing
    # even if libstdlib.a exists in TYPELISP_SYSROOT. Use the real runner binary
    # with a tiny compiler wrapper that compiles via the real sysroot so the
    # emitted assembly genuinely references tl_oom_abort while runner lookup
    # runs against TYPELISP_SYSROOT=$REAL_SPEED.
    RUNNER_BIN=$(sh "$ROOT/scripts/verify-codegen-cases.sh" --print-runner-bin)
    cat > "$WORK/wrap-compiler" <<EOF
#!/usr/bin/env sh
exec env -u TYPELISP_SYSROOT "$COMPILER" "\$@"
EOF
    chmod +x "$WORK/wrap-compiler"

    set +e
    TYPELISP_SYSROOT="$REAL_SPEED" \
        TYPELISP_CODEGEN_CASES_ROOT="$ROOT" \
        TYPELISP_CODEGEN_CASES_NATIVE_ROOT="$ROOT" \
        TYPELISP_CODEGEN_CASES_COMPILER="$WORK/wrap-compiler" \
        TYPELISP_CODEGEN_CASES_HOST=linux \
        CODEGEN_CASES_WORKDIR="$WORK/cc-missing-size" \
        "$RUNNER_BIN" \
        "$WORK/link-run-opt-s.cases" \
        > "$WORK/cc-missing-size.out" 2> "$WORK/cc-missing-size.err"
    _miss_rc=$?
    set -e
    [ "$_miss_rc" -ne 0 ] || fail_check "codegen-cases-runner opt s succeeded with missing libstdlib-s.a"
    grep -Fq "missing required prebuilt stdlib archive:" "$WORK/cc-missing-size.out" "$WORK/cc-missing-size.err" ||
        fail_check "codegen-cases-runner missing archive error absent: $(cat "$WORK/cc-missing-size.out" "$WORK/cc-missing-size.err")"
    grep -Fq "libstdlib-s.a" "$WORK/cc-missing-size.out" "$WORK/cc-missing-size.err" ||
        fail_check "codegen-cases-runner missing archive error did not name libstdlib-s.a: $(cat "$WORK/cc-missing-size.out" "$WORK/cc-missing-size.err")"

    # Also verify cc_link_static with args --opt-level=s fails loudly when
    # libstdlib-s.a is missing (even when libstdlib.a exists).
    cat > "$WORK/cc-link-static-missing.cases" <<EOF
do none
target -
opt -
args --opt-level=s
case c460-cc-link-static-missing
file test.s
.text
.extern tl_oom_abort
.globl _tl_start
_tl_start:
    call tl_oom_abort
end-file
sh cc_link_static "{{dir}}/test.s" "{{dir}}/program"
EOF
    set +e
    TYPELISP_SYSROOT="$REAL_SPEED" \
        TYPELISP_CODEGEN_CASES_ROOT="$ROOT" \
        TYPELISP_CODEGEN_CASES_NATIVE_ROOT="$ROOT" \
        TYPELISP_CODEGEN_CASES_COMPILER="$WORK/wrap-compiler" \
        TYPELISP_CODEGEN_CASES_HOST=linux \
        CODEGEN_CASES_WORKDIR="$WORK/cc-static-miss" \
        "$RUNNER_BIN" \
        "$WORK/cc-link-static-missing.cases" \
        > "$WORK/cc-static-miss.out" 2> "$WORK/cc-static-miss.err"
    _sm_rc=$?
    set -e
    [ "$_sm_rc" -ne 0 ] || fail_check "cc_link_static --opt-level=s succeeded with missing libstdlib-s.a"
    grep -Fq "libstdlib-s.a" "$WORK/cc-static-miss.out" "$WORK/cc-static-miss.err" ||
        fail_check "cc_link_static missing archive error did not name libstdlib-s.a: $(cat "$WORK/cc-static-miss.out" "$WORK/cc-static-miss.err")"
fi

echo "c460 -Os stdlib archive helper checks passed"
