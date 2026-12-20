#!/usr/bin/env sh
set -eu

# verify-backend-mir-regression.sh - Rattle backend MIR route, frame/size
# ceiling, cross-target emission, differential runtime, and negative-control
# verifier for Linux ELF64 and Windows COFF64.
#
# usage: scripts/verify-backend-mir-regression.sh [--self-test]

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

SELF_TEST=0
while [ "$#" -gt 0 ]; do
    case "$1" in
        --self-test)
            SELF_TEST=1
            shift
            ;;
        -h | --help)
            echo "usage: scripts/verify-backend-mir-regression.sh [--self-test]" >&2
            exit 0
            ;;
        *)
            echo "usage: scripts/verify-backend-mir-regression.sh [--self-test]" >&2
            exit 2
            ;;
    esac
done

GATE_FAIL_PREFIX='[mir-regression] FAIL: '
. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-ci-compiler-artifact.sh"
. "$ROOT/scripts/lib-bounded-pool.sh"

HOST_OS=linux
EXE_EXT=
HOST_TARGET=linux-x86_64
HOST_OBJ_EXT=o
case "$(uname -s)" in
    Linux*)
        HOST_OS=linux
        EXE_EXT=
        HOST_TARGET=linux-x86_64
        HOST_OBJ_EXT=o
        ;;
    MINGW* | MSYS* | CYGWIN*)
        HOST_OS=windows
        EXE_EXT=.exe
        HOST_TARGET=windows-x86_64
        HOST_OBJ_EXT=obj
        ;;
    *)
        fail "unsupported host OS: $(uname -s)"
        ;;
esac

native_path() {
    if [ "$HOST_OS" = windows ] && command -v cygpath >/dev/null 2>&1; then
        cygpath -m "$1"
    else
        printf '%s\n' "$1"
    fi
}

gate_compiler
gate_compiler_absolute
gate_require_compiler

INSPECT_SOURCE="src/tests/mir_route_fixture.tl"
SEEDED_SOURCE="tests/codegen/mir-regression/seeded_corpus.tl"
GROWTH_SOURCE="tests/codegen/mir-regression/growth_shapes.tl"
FALLBACK_SOURCE="tests/codegen/mir-regression/fallback_control.tl"

WORK_ROOT="$ROOT/target/backend-mir-regression"
OBS_ROOT="$WORK_ROOT/observations"
mkdir -p "$WORK_ROOT"

ensure_inspect_bin() {
    if [ -n "${TYPELISP_MIR_ROUTE_INSPECT_BIN:-}" ]; then
        [ -x "$TYPELISP_MIR_ROUTE_INSPECT_BIN" ] ||
            fail "TYPELISP_MIR_ROUTE_INSPECT_BIN is not executable: $TYPELISP_MIR_ROUTE_INSPECT_BIN"
        INSPECT_BIN=$TYPELISP_MIR_ROUTE_INSPECT_BIN
        return 0
    fi
    _inspect_src_dir="$ROOT/src"
    _inspect_stdlib_dir="$ROOT/stdlib"
    _source_hashes=$(
        find -L "$_inspect_src_dir" "$_inspect_stdlib_dir" -type f -exec sha256sum -- {} +
    )
    _source_hash=$(printf '%s\n' "$_source_hashes" | LC_ALL=C sort | ci_compiler_artifact_sha256_stdin)
    _compiler_hash=$(ci_compiler_artifact_sha256_stdin < "$COMPILER")
    _key=$(printf '%s\n' "$_compiler_hash" "$_source_hash" "$HOST_OS" "opt1" |
        ci_compiler_artifact_sha256_stdin)
    _cache_dir="$WORK_ROOT/inspect-$_key"
    INSPECT_BIN="$_cache_dir/mir-route-inspect$EXE_EXT"

    if [ ! -x "$INSPECT_BIN" ]; then
        (
            mkdir -p "$_cache_dir/build-lock"
            BOUNDED_POOL_LOCK_SECONDS=900 bounded_pool_lock "$_cache_dir/build-lock"
            _tmp=
            trap '[ -z "$_tmp" ] || rm -rf -- "$_tmp"; bounded_pool_unlock "$_cache_dir/build-lock"' EXIT
            trap 'exit 1' HUP INT TERM
            if [ ! -x "$INSPECT_BIN" ]; then
                _tmp=$(mktemp -d "$_cache_dir/.build.XXXXXX")
                "$COMPILER" build "$(native_path "$ROOT/$INSPECT_SOURCE")" \
                    --stdlib-root "$(native_path "$ROOT/stdlib")" \
                    --stdlib-root "$(native_path "$ROOT/src")" \
                    --opt-level 1 \
                    -o "$(native_path "$_tmp/mir-route-inspect$EXE_EXT")" >&2
                [ -s "$_tmp/mir-route-inspect$EXE_EXT" ] && [ -x "$_tmp/mir-route-inspect$EXE_EXT" ] ||
                    fail "mir-route-inspect build emitted no executable"
                mv -- "$_tmp/mir-route-inspect$EXE_EXT" "$INSPECT_BIN"
            fi
        )
    fi
}

run_inspect() {
    _ri_target=$1
    _ri_opt=$2
    _ri_source=$3
    _ri_obj=$4
    _ri_report=$5
    _ri_link=${6:-}

    _ri_stdlib_nat=$(native_path "$ROOT/stdlib")
    _ri_source_nat=$(native_path "$ROOT/$_ri_source")
    _ri_obj_nat=$(native_path "$_ri_obj")
    _ri_report_nat=$(native_path "$_ri_report")

    if [ -n "$_ri_link" ]; then
        _ri_link_nat=$(native_path "$_ri_link")
        MSYS2_ARG_CONV_EXCL='*' "$INSPECT_BIN" --inspect \
            --target "$_ri_target" \
            --opt-level "$_ri_opt" \
            --stdlib-root "$_ri_stdlib_nat" \
            --source "$_ri_source_nat" \
            --object "$_ri_obj_nat" \
            --link "$_ri_link_nat" \
            --report "$_ri_report_nat"
    else
        MSYS2_ARG_CONV_EXCL='*' "$INSPECT_BIN" --inspect \
            --target "$_ri_target" \
            --opt-level "$_ri_opt" \
            --stdlib-root "$_ri_stdlib_nat" \
            --source "$_ri_source_nat" \
            --object "$_ri_obj_nat" \
            --report "$_ri_report_nat"
    fi
}

# check_report_tsv REPORT LABEL MIN_MIR_FNS MAX_FRAME_BYTES MAX_FN_CODE_BYTES \
#     MAX_TOTAL_CODE_BYTES MIN_COLD_FNS REQUIRED_COLD_SYM PER_FN_FRAME_LIMITS
#
# PER_FN_FRAME_LIMITS is a comma-separated list of `symbol=max_frame_bytes` or `-`.
check_report_tsv() {
    _cr_report=$1
    _cr_label=$2
    _cr_min_mir=$3
    _cr_max_frame=$4
    _cr_max_fn_bytes=$5
    _cr_max_total_bytes=$6
    _cr_min_cold=$7
    _cr_cold_sym=$8
    _cr_fn_frames=$9

    [ -s "$_cr_report" ] || {
        echo "[mir-regression] $_cr_label: missing report: $_cr_report" >&2
        return 1
    }

    awk -F '\t' \
        -v label="$_cr_label" \
        -v min_mir="$_cr_min_mir" \
        -v max_frame="$_cr_max_frame" \
        -v max_fn_bytes="$_cr_max_fn_bytes" \
        -v max_total_bytes="$_cr_max_total_bytes" \
        -v min_cold="$_cr_min_cold" \
        -v cold_sym="$_cr_cold_sym" \
        -v fn_frames="$_cr_fn_frames" '
        BEGIN {
            bad = 0
            saw_summary = 0
            if (fn_frames != "" && fn_frames != "-") {
                nlim = split(fn_frames, items, ",")
                for (i = 1; i <= nlim; i++) {
                    eq = index(items[i], "=")
                    if (eq > 1) {
                        sym = substr(items[i], 1, eq - 1)
                        lim = substr(items[i], eq + 1) + 0
                        req_frame[sym] = lim
                    }
                }
            }
        }
        {
            sub(/\r$/, "", $0)
        }
        $1 == "summary" && $2 == "eligible_fns" { next }
        $1 == "summary" {
            saw_summary = 1
            eligible_fns = $2 + 0
            mir_fns = $3 + 0
            fallback_fns = $4 + 0
            cold_fns = $5 + 0
            total_code_bytes = $6 + 0
            next
        }
        $1 == "fn" && $2 == "symbol" { next }
        $1 == "fn" {
            sym = $2
            route = $3
            reason = $4
            cold = $5 + 0
            frame = $6 + 0
            code = $8 + 0
            seen[sym] = 1
            if (route == "fallback") {
                printf "[mir-regression] %s: unexpected MIR fallback: %s (%s)\n", label, sym, reason > "/dev/stderr"
                bad = 1
                next
            }
            if (route != "mir") {
                printf "[mir-regression] %s: unknown route for %s: %s\n", label, sym, route > "/dev/stderr"
                bad = 1
                next
            }
            if (sym == cold_sym) {
                saw_cold_sym = 1
                if (cold != 1) {
                    printf "[mir-regression] %s: expected cold=1 for %s, got cold=%d\n", label, sym, cold > "/dev/stderr"
                    bad = 1
                }
            }
            if (sym in req_frame) {
                if (frame > req_frame[sym]) {
                    printf "[mir-regression] %s: frame_bytes ceiling exceeded for %s: %d > %d\n", label, sym, frame, req_frame[sym] > "/dev/stderr"
                    bad = 1
                }
            }
            if (frame > max_frame) {
                printf "[mir-regression] %s: frame_bytes ceiling exceeded for %s: %d > %d\n", label, sym, frame, max_frame > "/dev/stderr"
                bad = 1
            }
            if (code > max_fn_bytes) {
                printf "[mir-regression] %s: code_bytes ceiling exceeded for %s: %d > %d\n", label, sym, code, max_fn_bytes > "/dev/stderr"
                bad = 1
            }
            next
        }
        END {
            if (!saw_summary) {
                printf "[mir-regression] %s: missing summary row in report\n", label > "/dev/stderr"
                exit 1
            }
            if (fallback_fns != 0) {
                printf "[mir-regression] %s: fallback_fns=%d (expected 0)\n", label, fallback_fns > "/dev/stderr"
                bad = 1
            }
            if (mir_fns < min_mir) {
                printf "[mir-regression] %s: mir_fns=%d < min_mir_fns=%d\n", label, mir_fns, min_mir > "/dev/stderr"
                bad = 1
            }
            if (mir_fns != eligible_fns) {
                printf "[mir-regression] %s: mir_fns=%d != eligible_fns=%d\n", label, mir_fns, eligible_fns > "/dev/stderr"
                bad = 1
            }
            if (cold_fns < min_cold) {
                printf "[mir-regression] %s: cold_fns=%d < min_cold_fns=%d\n", label, cold_fns, min_cold > "/dev/stderr"
                bad = 1
            }
            if (cold_sym != "" && cold_sym != "-" && !saw_cold_sym) {
                printf "[mir-regression] %s: missing required cold symbol %s\n", label, cold_sym > "/dev/stderr"
                bad = 1
            }
            for (sym in req_frame) {
                if (!(sym in seen)) {
                    printf "[mir-regression] %s: missing required bounded-frame symbol %s\n", label, sym > "/dev/stderr"
                    bad = 1
                }
            }
            if (total_code_bytes > max_total_bytes) {
                printf "[mir-regression] %s: total_code_bytes ceiling exceeded: %d > %d\n", label, total_code_bytes, max_total_bytes > "/dev/stderr"
                bad = 1
            }
            if (bad) exit 1
        }
    ' "$_cr_report"
}

run_capture() {
    _rc_bin=$1
    _rc_mode=$2
    _rc_prefix=$3
    [ -x "$_rc_bin" ] || fail "binary is not executable: $_rc_bin"
    : > "$_rc_prefix.stdout"
    : > "$_rc_prefix.stderr"
    set +e
    "$_rc_bin" "$_rc_mode" > "$_rc_prefix.stdout" 2> "$_rc_prefix.stderr"
    _rc_status=$?
    set -e
    printf '%s\n' "$_rc_status" > "$_rc_prefix.exit"
}

# diff_observations LABEL EXPECTED_EXIT REF_PREFIX CAND_PREFIX [EXPECTED_STDOUT]
diff_observations() {
    _do_label=$1
    _do_expected_exit=$2
    _do_ref=$3
    _do_cand=$4
    _do_expected_stdout=${5:-}

    _do_ref_exit=$(tr -d '\r\n' < "$_do_ref.exit")
    _do_cand_exit=$(tr -d '\r\n' < "$_do_cand.exit")

    if [ "$_do_ref_exit" != "$_do_expected_exit" ]; then
        echo "[mir-regression] $_do_label: differential exit mismatch (reference -O0 exit=$_do_ref_exit expected=$_do_expected_exit)" >&2
        return 1
    fi
    if [ "$_do_cand_exit" != "$_do_expected_exit" ]; then
        echo "[mir-regression] $_do_label: differential exit mismatch (candidate -O2 exit=$_do_cand_exit expected=$_do_expected_exit reference=$_do_ref_exit)" >&2
        return 1
    fi
    if [ "$_do_ref_exit" != "$_do_cand_exit" ]; then
        echo "[mir-regression] $_do_label: differential exit mismatch (reference=$_do_ref_exit candidate=$_do_cand_exit)" >&2
        return 1
    fi
    if ! cmp -s "$_do_ref.stdout" "$_do_cand.stdout"; then
        echo "[mir-regression] $_do_label: differential stdout mismatch (-O0 vs -O2)" >&2
        if command -v diff >/dev/null 2>&1; then
            diff -u "$_do_ref.stdout" "$_do_cand.stdout" >&2 || true
        fi
        return 1
    fi
    if ! cmp -s "$_do_ref.stderr" "$_do_cand.stderr"; then
        echo "[mir-regression] $_do_label: differential stderr mismatch (-O0 vs -O2)" >&2
        if command -v diff >/dev/null 2>&1; then
            diff -u "$_do_ref.stderr" "$_do_cand.stderr" >&2 || true
        fi
        return 1
    fi
    if [ -n "$_do_expected_stdout" ]; then
        _do_line=$(tr -d '\r\n' < "$_do_cand.stdout")
        if [ "$_do_line" != "$_do_expected_stdout" ]; then
            echo "[mir-regression] $_do_label: golden checksum mismatch (expected '$_do_expected_stdout', got '$_do_line')" >&2
            return 1
        fi
    fi
    return 0
}

expect_failure_with() {
    _ef_name=$1
    _ef_log=$2
    _ef_needle1=$3
    _ef_needle2=${4:-}
    shift 4
    set +e
    "$@" > "$_ef_log" 2>&1
    _ef_rc=$?
    set -e
    if [ "$_ef_rc" -eq 0 ]; then
        echo "[mir-regression] negative control '$_ef_name' unexpectedly succeeded" >&2
        cat "$_ef_log" >&2 || true
        exit 1
    fi
    if ! grep -Fq "$_ef_needle1" "$_ef_log"; then
        echo "[mir-regression] negative control '$_ef_name' missed expected diagnostic '$_ef_needle1'" >&2
        cat "$_ef_log" >&2 || true
        exit 1
    fi
    if [ -n "$_ef_needle2" ] && ! grep -Fq "$_ef_needle2" "$_ef_log"; then
        echo "[mir-regression] negative control '$_ef_name' missed expected diagnostic '$_ef_needle2'" >&2
        cat "$_ef_log" >&2 || true
        exit 1
    fi
    _ef_first=$(grep -F "$_ef_needle1" "$_ef_log" | head -n 1)
    echo "[mir-regression] PASS negative-control $_ef_name -> $_ef_first"
}

run_negative_controls() {
    _nc_dir="$WORK_ROOT/negative-controls"
    rm -rf "$_nc_dir"
    mkdir -p "$_nc_dir"

    # 1a. Real-compiler forced MIR fallback at -O2 (precheck:sym-runtime).
    run_inspect "$HOST_TARGET" 2 "$FALLBACK_SOURCE" \
        "$_nc_dir/fallback-o2.$HOST_OBJ_EXT" \
        "$_nc_dir/fallback-o2.tsv" ||
        fail "fallback_control.tl -O2 inspect failed"
    expect_failure_with \
        "forced-fallback-o2-sym-runtime" \
        "$_nc_dir/nc-fb-o2.log" \
        "unexpected MIR fallback: tl_atomic_i64_load_ptr" \
        "(precheck:sym-runtime)" \
        check_report_tsv "$_nc_dir/fallback-o2.tsv" "neg-fb-o2" 1 336 4096 16384 0 - -

    # 1b. Real-compiler forced MIR fallback at unframed -O0 (precheck:instr-shape).
    run_inspect "$HOST_TARGET" 0 "$FALLBACK_SOURCE" \
        "$_nc_dir/fallback-o0.$HOST_OBJ_EXT" \
        "$_nc_dir/fallback-o0.tsv" ||
        fail "fallback_control.tl -O0 inspect failed"
    expect_failure_with \
        "forced-fallback-o0-instr-shape" \
        "$_nc_dir/nc-fb-o0.log" \
        "unexpected MIR fallback: _tl_fallback_control_call_fallback_control (precheck:instr-shape)" \
        "" \
        check_report_tsv "$_nc_dir/fallback-o0.tsv" "neg-fb-o0" 1 336 4096 16384 0 - -

    # 1c. Synthetic TSV oracle check for forced fallback + reason reporting.
    cat > "$_nc_dir/synth-fallback.tsv" <<'EOF'
summary	eligible_fns	mir_fns	fallback_fns	cold_fns	total_code_bytes	legacy_asm_bytes
summary	2	1	1	0	64	128
fn	symbol	route	reason	cold	frame_bytes	mir_instrs	code_bytes
fn	_tl_ok_fn	mir	-	0	24	12	64
fn	_tl_synth_fb	fallback	lower:regalloc	0	0	0	0
EOF
    expect_failure_with \
        "forced-fallback-tsv-oracle" \
        "$_nc_dir/nc-fb-tsv.log" \
        "unexpected MIR fallback: _tl_synth_fb (lower:regalloc)" \
        "" \
        check_report_tsv "$_nc_dir/synth-fallback.tsv" "neg-fb-tsv" 1 336 4096 16384 0 - -

    # 2. Excessive frame growth & excessive code-size growth on a real emitted report.
    _nc_base_report="$WORK_ROOT/seeded_corpus.$HOST_TARGET.tsv"
    if [ ! -s "$_nc_base_report" ]; then
        run_inspect "$HOST_TARGET" 2 "$SEEDED_SOURCE" \
            "$_nc_dir/seeded.$HOST_OBJ_EXT" \
            "$_nc_dir/seeded.tsv" ||
            fail "seeded_corpus.tl -O2 inspect failed in self-test"
        _nc_base_report="$_nc_dir/seeded.tsv"
    fi

    expect_failure_with \
        "excessive-frame-growth-per-fn" \
        "$_nc_dir/nc-frame-fn.log" \
        "frame_bytes ceiling exceeded for _tl_seeded_corpus_rec_fib_bounded:" \
        "> 8" \
        check_report_tsv "$_nc_base_report" "neg-frame-fn" 1 512 8192 65536 0 - \
        "_tl_seeded_corpus_rec_fib_bounded=8"

    expect_failure_with \
        "excessive-frame-growth-global" \
        "$_nc_dir/nc-frame-global.log" \
        "frame_bytes ceiling exceeded for " \
        "> 8" \
        check_report_tsv "$_nc_base_report" "neg-frame-global" 1 8 8192 65536 0 - -

    expect_failure_with \
        "excessive-code-size-per-fn" \
        "$_nc_dir/nc-code-fn.log" \
        "code_bytes ceiling exceeded for " \
        "> 32" \
        check_report_tsv "$_nc_base_report" "neg-code-fn" 1 512 32 65536 0 - -

    expect_failure_with \
        "excessive-code-size-total" \
        "$_nc_dir/nc-code-total.log" \
        "total_code_bytes ceiling exceeded:" \
        "> 64" \
        check_report_tsv "$_nc_base_report" "neg-code-total" 1 512 8192 64 0 - -

    # 3. Differential negative controls: wrong result (stdout, exit) and wrong trap.
    printf '0\n' > "$_nc_dir/ref-ok.exit"
    printf 'seeded_corpus=12345\n' > "$_nc_dir/ref-ok.stdout"
    : > "$_nc_dir/ref-ok.stderr"

    printf '0\n' > "$_nc_dir/cand-bad-stdout.exit"
    printf 'seeded_corpus=99999\n' > "$_nc_dir/cand-bad-stdout.stdout"
    : > "$_nc_dir/cand-bad-stdout.stderr"
    expect_failure_with \
        "wrong-result-stdout" \
        "$_nc_dir/nc-diff-stdout.log" \
        "differential stdout mismatch (-O0 vs -O2)" \
        "" \
        diff_observations "neg-stdout" 0 "$_nc_dir/ref-ok" "$_nc_dir/cand-bad-stdout" "seeded_corpus=12345"

    expect_failure_with \
        "shared-miscompile-golden-mismatch" \
        "$_nc_dir/nc-diff-golden.log" \
        "golden checksum mismatch (expected 'seeded_corpus=12345', got 'seeded_corpus=99999')" \
        "" \
        diff_observations "neg-golden" 0 "$_nc_dir/cand-bad-stdout" "$_nc_dir/cand-bad-stdout" "seeded_corpus=12345"

    printf '1\n' > "$_nc_dir/cand-bad-exit.exit"
    printf 'seeded_corpus=12345\n' > "$_nc_dir/cand-bad-exit.stdout"
    : > "$_nc_dir/cand-bad-exit.stderr"
    expect_failure_with \
        "wrong-result-exit" \
        "$_nc_dir/nc-diff-exit.log" \
        "differential exit mismatch (candidate -O2 exit=1 expected=0 reference=0)" \
        "" \
        diff_observations "neg-exit" 0 "$_nc_dir/ref-ok" "$_nc_dir/cand-bad-exit" "seeded_corpus=12345"

    printf '134\n' > "$_nc_dir/ref-trap.exit"
    : > "$_nc_dir/ref-trap.stdout"
    printf 'array index out of bounds\n' > "$_nc_dir/ref-trap.stderr"

    printf '0\n' > "$_nc_dir/cand-no-trap.exit"
    printf 'unreachable=0\n' > "$_nc_dir/cand-no-trap.stdout"
    : > "$_nc_dir/cand-no-trap.stderr"
    expect_failure_with \
        "wrong-trap-return-vs-134" \
        "$_nc_dir/nc-diff-trap-ret.log" \
        "differential exit mismatch (candidate -O2 exit=0 expected=134 reference=134)" \
        "" \
        diff_observations "neg-trap-ret" 134 "$_nc_dir/ref-trap" "$_nc_dir/cand-no-trap"

    printf '135\n' > "$_nc_dir/cand-wrong-trap.exit"
    : > "$_nc_dir/cand-wrong-trap.stdout"
    printf 'integer division or remainder error\n' > "$_nc_dir/cand-wrong-trap.stderr"
    expect_failure_with \
        "wrong-trap-135-vs-134" \
        "$_nc_dir/nc-diff-trap-code.log" \
        "differential exit mismatch (candidate -O2 exit=135 expected=134 reference=134)" \
        "" \
        diff_observations "neg-trap-code" 134 "$_nc_dir/ref-trap" "$_nc_dir/cand-wrong-trap"

    echo "[mir-regression] all 12 negative controls passed"
}

ensure_inspect_bin

if [ "$SELF_TEST" -eq 1 ]; then
    run_negative_controls
    echo "backend MIR regression self-tests passed"
    exit 0
fi

rm -rf "$OBS_ROOT"
mkdir -p "$OBS_ROOT"

SEEDED_GOLDEN_STDOUT='seeded_corpus=2332916710333259'
GROWTH_GOLDEN_STDOUT='growth_shapes=2121540499660570'
SEEDED_REC_LIMITS='_tl_seeded_corpus_rec_fib_bounded=128,_tl_seeded_corpus_rec_ack_bounded=128,_tl_seeded_corpus_rec_tree_fold=160,_tl_seeded_corpus_rec_mutual_even=128,_tl_seeded_corpus_rec_mutual_odd=128,_tl_seeded_corpus_rec_expr_eval=160'
GROWTH_FRAME_LIMITS='_tl_growth_shapes_growth_rec_deep=128,_tl_growth_shapes_growth_wide_live_pressure=256'

# ---- 1. seeded_corpus.tl: emit -O2 for Linux & Windows (link host-native once) ----
SEEDED_O2_BIN="$WORK_ROOT/seeded_corpus.o2$EXE_EXT"
SEEDED_O0_BIN="$WORK_ROOT/seeded_corpus.o0$EXE_EXT"
for target in linux-x86_64 windows-x86_64; do
    if [ "$target" = windows-x86_64 ]; then
        obj="$WORK_ROOT/seeded_corpus.$target.obj"
        max_total=38000
    else
        obj="$WORK_ROOT/seeded_corpus.$target.o"
        max_total=36000
    fi
    report="$WORK_ROOT/seeded_corpus.$target.tsv"
    link_arg=
    [ "$target" != "$HOST_TARGET" ] || link_arg=$SEEDED_O2_BIN
    run_inspect "$target" 2 "$SEEDED_SOURCE" "$obj" "$report" "$link_arg" ||
        fail "seeded_corpus -O2 inspect failed for $target"
    check_report_tsv "$report" "seeded_corpus:$target" \
        60 336 5120 "$max_total" 1 "_tl_seeded_corpus_cold_diagnostic_checksum" \
        "$SEEDED_REC_LIMITS" || exit 1
    echo "[mir-regression] PASS route+ceilings seeded_corpus:$target ($(awk -F '\t' '$1=="summary" && $2!="eligible_fns" { printf "mir=%s fallback=%s cold=%s bytes=%s", $3, $4, $5, $6 }' "$report"))"
done

"$COMPILER" build "$(native_path "$ROOT/$SEEDED_SOURCE")" \
    --target "$HOST_TARGET" \
    --opt-level 0 \
    --stdlib-root "$(native_path "$ROOT/stdlib")" \
    -o "$(native_path "$SEEDED_O0_BIN")" || fail "seeded_corpus -O0 reference build failed"

for spec in \
    "run:0:$SEEDED_GOLDEN_STDOUT" \
    "trap-bounds:134:" \
    "trap-div0:135:" \
    "trap-div-overflow:135:"; do
    mode=${spec%%:*}
    rest=${spec#*:}
    want_exit=${rest%%:*}
    want_stdout=${rest#*:}
    ref_prefix="$OBS_ROOT/seeded_corpus-$mode.opt0"
    cand_prefix="$OBS_ROOT/seeded_corpus-$mode.opt2"
    run_capture "$SEEDED_O0_BIN" "$mode" "$ref_prefix"
    run_capture "$SEEDED_O2_BIN" "$mode" "$cand_prefix"
    diff_observations "seeded_corpus:$mode" "$want_exit" \
        "$ref_prefix" "$cand_prefix" "$want_stdout" || exit 1
    echo "[mir-regression] PASS diff seeded_corpus:$mode exit=$want_exit"
done
printf 'mir-verified\n' > "$OBS_ROOT/seeded_corpus.mir-verified"

# ---- 2. growth_shapes.tl: emit -O2 for Linux & Windows (link host-native once) ----
GROWTH_O2_BIN="$WORK_ROOT/growth_shapes.o2$EXE_EXT"
GROWTH_O0_BIN="$WORK_ROOT/growth_shapes.o0$EXE_EXT"
for target in linux-x86_64 windows-x86_64; do
    if [ "$target" = windows-x86_64 ]; then
        obj="$WORK_ROOT/growth_shapes.$target.obj"
        min_mir=40
        max_total=58000
    else
        obj="$WORK_ROOT/growth_shapes.$target.o"
        min_mir=35
        max_total=56000
    fi
    report="$WORK_ROOT/growth_shapes.$target.tsv"
    link_arg=
    [ "$target" != "$HOST_TARGET" ] || link_arg=$GROWTH_O2_BIN
    run_inspect "$target" 2 "$GROWTH_SOURCE" "$obj" "$report" "$link_arg" ||
        fail "growth_shapes -O2 inspect failed for $target"
    check_report_tsv "$report" "growth_shapes:$target" \
        "$min_mir" 336 14000 "$max_total" 0 - "$GROWTH_FRAME_LIMITS" || exit 1
    echo "[mir-regression] PASS route+ceilings growth_shapes:$target ($(awk -F '\t' '$1=="summary" && $2!="eligible_fns" { printf "mir=%s fallback=%s cold=%s bytes=%s", $3, $4, $5, $6 }' "$report"))"
done

"$COMPILER" build "$(native_path "$ROOT/$GROWTH_SOURCE")" \
    --target "$HOST_TARGET" \
    --opt-level 0 \
    --stdlib-root "$(native_path "$ROOT/stdlib")" \
    -o "$(native_path "$GROWTH_O0_BIN")" || fail "growth_shapes -O0 reference build failed"

run_capture "$GROWTH_O0_BIN" run "$OBS_ROOT/growth_shapes-run.opt0"
run_capture "$GROWTH_O2_BIN" run "$OBS_ROOT/growth_shapes-run.opt2"
diff_observations "growth_shapes:run" 0 \
    "$OBS_ROOT/growth_shapes-run.opt0" \
    "$OBS_ROOT/growth_shapes-run.opt2" \
    "$GROWTH_GOLDEN_STDOUT" || exit 1
echo "[mir-regression] PASS diff growth_shapes:run exit=0"
printf 'mir-verified\n' > "$OBS_ROOT/growth_shapes.mir-verified"

# ---- 3. Fast inline negative controls ----
run_negative_controls

echo "backend MIR regression suite passed (host=$HOST_OS)"
