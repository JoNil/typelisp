#!/usr/bin/env sh
set -eu

# verify-compile-profile.sh - smoke compile-profile detail output.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

. "$ROOT/scripts/lib-native-link.sh"
. "$ROOT/scripts/lib-native-kill.sh"
native_link_detect_host
configure_toolchain

GATE_FAIL_PREFIX='FAIL: '
. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-ci-timing.sh"
gate_compiler
gate_compiler_absolute
gate_require_compiler

case "${TYPELISP_COMPILE_PROFILE_WORKERS-6}" in
    1 | 2 | 3 | 4 | 5 | 6) COMPILE_PROFILE_WORKERS=${TYPELISP_COMPILE_PROFILE_WORKERS-6} ;;
    *) echo "TYPELISP_COMPILE_PROFILE_WORKERS must be an integer from 1 to 6: $TYPELISP_COMPILE_PROFILE_WORKERS" >&2; exit 2 ;;
esac
if [ "${TYPELISP_COMPILE_PROFILE_WORKERS+x}" != x ] && [ "${BOOTSTRAP_JOBS:-}" = 1 ]; then
    COMPILE_PROFILE_WORKERS=1
fi

WORKDIR="$ROOT/target/compile-profile-verify/$NL_HOST_OS"
rm -rf "$WORKDIR"
mkdir -p "$WORKDIR"
. "$ROOT/scripts/lib-fixture-inventory.sh"
fixture_inventory_load tests/fixtures/profile-import-order.fixtures.cases "$WORKDIR/import-order.tsv"
TAB=$(printf '\t')

PROFILE_ASM="$WORKDIR/typelisp-profile.s"
PROFILE_OBJ="$WORKDIR/typelisp-profile.$NL_OBJ_EXT"
PROFILE_BIN="$WORKDIR/typelisp-profile$NL_BIN_EXT"
SURFACE_HYDRATED_ASM="$WORKDIR/surface-hydrated.s"
SURFACE_HYDRATED_STDOUT="$WORKDIR/surface-hydrated.stdout"
SURFACE_HYDRATED_STDERR="$WORKDIR/surface-hydrated.stderr"
SURFACE_SOURCE_ASM="$WORKDIR/surface-source.s"
SURFACE_SOURCE_STDOUT="$WORKDIR/surface-source.stdout"
SURFACE_SOURCE_STDERR="$WORKDIR/surface-source.stderr"
SUMMARY_ASM="$WORKDIR/typelisp-summary.s"
SUMMARY_OBJ="$WORKDIR/typelisp-summary.$NL_OBJ_EXT"
SUMMARY_BIN="$WORKDIR/typelisp-summary$NL_BIN_EXT"
SUMMARY_CHECK_STDOUT="$WORKDIR/summary-check.stdout"
SUMMARY_CHECK_STDERR="$WORKDIR/summary-check.stderr"
SUMMARY_OUTPUT_ASM="$WORKDIR/summary-output.s"
NORMAL_CHECK_STDOUT="$WORKDIR/normal-check.stdout"
NORMAL_CHECK_STDERR="$WORKDIR/normal-check.stderr"
NORMAL_OUTPUT_ASM="$WORKDIR/normal-output.s"
DETACH_NOCHANGE_ASM="$WORKDIR/macro-detach-nochange.s"
DETACH_NOCHANGE_STDOUT="$WORKDIR/macro-detach-nochange.stdout"
DETACH_NOCHANGE_STDERR="$WORKDIR/macro-detach-nochange.stderr"
DETACH_CHANGED_ASM="$WORKDIR/macro-detach-changed.s"
DETACH_CHANGED_STDOUT="$WORKDIR/macro-detach-changed.stdout"
DETACH_CHANGED_STDERR="$WORKDIR/macro-detach-changed.stderr"
PEAK_RESET_STDOUT="$WORKDIR/profile-peak-reset.stdout"
PEAK_RESET_STDERR="$WORKDIR/profile-peak-reset.stderr"
NESTED_CHILD_STDOUT="$WORKDIR/profile-nested-child.stdout"
NESTED_CHILD_STDERR="$WORKDIR/profile-nested-child.stderr"
REPL_TOTAL_INPUT="$WORKDIR/profile-repl-total.in"
REPL_TOTAL_STDOUT="$WORKDIR/profile-repl-total.stdout"
REPL_TOTAL_STDERR="$WORKDIR/profile-repl-total.stderr"
BUILD_STDOUT="$WORKDIR/profile-build.stdout"
BUILD_STDERR="$WORKDIR/profile-build.stderr"
CHECK_STDOUT="$WORKDIR/profile-check.stdout"
CHECK_STDERR="$WORKDIR/profile-check.stderr"
COMPTIME_HOST_SMOKE_STDOUT="$WORKDIR/comptime-host-smoke.stdout"
COMPTIME_HOST_SMOKE_STDERR="$WORKDIR/comptime-host-smoke.stderr"
COMPTIME_HOST_SMOKE_ASM="$WORKDIR/comptime-host-smoke.s"
COMPTIME_HOST_SMOKE_OBJ="$WORKDIR/comptime-host-smoke.$NL_OBJ_EXT"
COMPTIME_HOST_SMOKE_BIN="$WORKDIR/comptime-host-smoke$NL_BIN_EXT"
BUILD_CLI_TEST_STDOUT="$WORKDIR/profile-build-cli-test.stdout"
BUILD_CLI_TEST_STDERR="$WORKDIR/profile-build-cli-test.stderr"
STDLIB_TLCI_DIR="$WORKDIR/stdlib-tlci-dispatch"
STDLIB_TLCI_EMBEDDED_ASM="$STDLIB_TLCI_DIR/embedded.s"
STDLIB_TLCI_EMBEDDED_STDOUT="$STDLIB_TLCI_DIR/embedded.stdout"
STDLIB_TLCI_EMBEDDED_STDERR="$STDLIB_TLCI_DIR/embedded.stderr"
STDLIB_TLCI_SOURCE_ASM="$STDLIB_TLCI_DIR/source.s"
STDLIB_TLCI_SOURCE_STDOUT="$STDLIB_TLCI_DIR/source.stdout"
STDLIB_TLCI_SOURCE_STDERR="$STDLIB_TLCI_DIR/source.stderr"
VECTOR_CORE_STDOUT="$WORKDIR/profile-vector-core.stdout"
VECTOR_CORE_STDERR="$WORKDIR/profile-vector-core.stderr"
VECTOR_FULL_STDOUT="$WORKDIR/profile-vector-full.stdout"
VECTOR_FULL_STDERR="$WORKDIR/profile-vector-full.stderr"
POOL_PREPARE_STDOUT="$WORKDIR/profile-macro-pool-prepare.stdout"
POOL_PREPARE_STDERR="$WORKDIR/profile-macro-pool-prepare.stderr"
MODULE_VIEW_ASM="$WORKDIR/profile-module-view-release.s"
MODULE_VIEW_STDOUT="$WORKDIR/profile-module-view-release.stdout"
MODULE_VIEW_STDERR="$WORKDIR/profile-module-view-release.stderr"
VECTOR_ONE_ASM="$WORKDIR/profile-vector-one.s"
VECTOR_ONE_STDOUT="$WORKDIR/profile-vector-one.stdout"
VECTOR_ONE_STDERR="$WORKDIR/profile-vector-one.stderr"
VECTOR_FIVE_ASM="$WORKDIR/profile-vector-five.s"
VECTOR_FIVE_STDOUT="$WORKDIR/profile-vector-five.stdout"
VECTOR_FIVE_STDERR="$WORKDIR/profile-vector-five.stderr"
VECTOR_STRUCT_ASM="$WORKDIR/profile-vector-struct-full.s"
VECTOR_STRUCT_STDOUT="$WORKDIR/profile-vector-struct-full.stdout"
VECTOR_STRUCT_STDERR="$WORKDIR/profile-vector-struct-full.stderr"
VECTOR_STRUCT_CHECK_STDOUT="$WORKDIR/profile-vector-struct-full-check.stdout"
VECTOR_STRUCT_CHECK_STDERR="$WORKDIR/profile-vector-struct-full-check.stderr"
GEN_IMPORT_STDOUT="$WORKDIR/profile-generated-import.stdout"
GEN_IMPORT_STDERR="$WORKDIR/profile-generated-import.stderr"
CTFE_SPLICE_STDOUT="$WORKDIR/profile-ctfe-splice.stdout"
CTFE_SPLICE_STDERR="$WORKDIR/profile-ctfe-splice.stderr"
PENDING_LAYOUT_STDOUT="$WORKDIR/profile-pending-layouts.stdout"
PENDING_LAYOUT_STDERR="$WORKDIR/profile-pending-layouts.stderr"
RESULT_IMPORT_STDOUT="$WORKDIR/profile-result-import.stdout"
RESULT_IMPORT_STDERR="$WORKDIR/profile-result-import.stderr"
CROSS_SINGLE_STDOUT="$WORKDIR/profile-cross-single.stdout"
CROSS_SINGLE_STDERR="$WORKDIR/profile-cross-single.stderr"
GEN_IMPORT_INERT_STDOUT="$WORKDIR/profile-generated-import-inert.stdout"
GEN_IMPORT_INERT_STDERR="$WORKDIR/profile-generated-import-inert.stderr"
REPLAY_STDOUT="$WORKDIR/profile-generated-replay.stdout"
REPLAY_STDERR="$WORKDIR/profile-generated-replay.stderr"
LAYOUT_STDOUT="$WORKDIR/profile-layout.stdout"
LAYOUT_STDERR="$WORKDIR/profile-layout.stderr"
CONCAT_ASM="$WORKDIR/profile-string-concat.s"
CONCAT_STDOUT="$WORKDIR/profile-string-concat.stdout"
CONCAT_STDERR="$WORKDIR/profile-string-concat.stderr"
SPECIALIZATION_ASM="$WORKDIR/profile-specialization.s"
SPECIALIZATION_STDOUT="$WORKDIR/profile-specialization.stdout"
SPECIALIZATION_STDERR="$WORKDIR/profile-specialization.stderr"
OPT_ASM="$WORKDIR/profile-opt.s"
OPT_STDOUT="$WORKDIR/profile-opt.stdout"
OPT_STDERR="$WORKDIR/profile-opt.stderr"
SELFHOST_STDOUT="$WORKDIR/profile-selfhost.stdout"
SELFHOST_STDERR="$WORKDIR/profile-selfhost.stderr"
BATCH_LIST="$WORKDIR/profile-batch.txt"
BATCH_STDOUT="$WORKDIR/profile-batch.stdout"
BATCH_STDERR="$WORKDIR/profile-batch.stderr"
BATCH_ARITH="$WORKDIR/profile-batch-arithmetic.s"
BATCH_FUNCTIONS="$WORKDIR/profile-batch-functions.s"
BATCH_SINGLE_ARITH="$WORKDIR/profile-single-arithmetic.s"
BATCH_SINGLE_FUNCTIONS="$WORKDIR/profile-single-functions.s"
BATCH_SINGLE_STDOUT="$WORKDIR/profile-single.stdout"
BATCH_SINGLE_STDERR="$WORKDIR/profile-single.stderr"
NORMAL_BATCH_LIST="$WORKDIR/normal-batch.txt"
NORMAL_BATCH_STDOUT="$WORKDIR/normal-batch.stdout"
NORMAL_BATCH_STDERR="$WORKDIR/normal-batch.stderr"
NORMAL_BATCH_ARITH="$WORKDIR/normal-batch-arithmetic.s"
NORMAL_BATCH_FUNCTIONS="$WORKDIR/normal-batch-functions.s"
WINDOWS_MEMORY_DIR="$WORKDIR/windows-memory"
FAILED_BATCH_LIST="$WORKDIR/failed-batch.txt"
FAILED_BATCH_STDOUT="$WORKDIR/failed-batch.stdout"
FAILED_BATCH_STDERR="$WORKDIR/failed-batch.stderr"
FAILED_BATCH_FIRST="$WORKDIR/failed-batch-first.s"
FAILED_BATCH_SECOND="$WORKDIR/missing/failed-batch-second.s"

batch_path() {
    if [ "$NL_HOST_OS" = windows ] && command -v cygpath >/dev/null 2>&1; then
        cygpath -m "$1"
    else
        printf '%s\n' "$1"
    fi
}

show_failure_logs() {
    _stdout=$1
    _stderr=$2
    echo "stdout:" >&2
    sed 's/^/  /' "$_stdout" >&2 || true
    echo "stderr:" >&2
    sed 's/^/  /' "$_stderr" >&2 || true
}

# lane NAME COMMAND [ARG ...]: run COMMAND as a background lane's body, then
# record its last step and its total. step MESSAGE: announce the lane's next
# step and record the row of the one before it (case MESSAGE, phase LANE).
lane() {
    init_worker_traps
    LANE=$1
    LANE_STEP=
    shift
    if ci_timing_enabled; then
        ci_timing_set_now_ms
        lane_started=$CI_TIMING_NOW_MS
    fi
    "$@"
    finish_step
    if ci_timing_enabled; then
        ci_timing_record_elapsed "$LANE" lane "$((CI_TIMING_NOW_MS - lane_started))" 0
    fi
}

finish_step() {
    if ci_timing_enabled; then
        ci_timing_set_now_ms
        [ -z "$LANE_STEP" ] ||
            ci_timing_record_elapsed "$LANE_STEP" "$LANE" "$((CI_TIMING_NOW_MS - step_started))" 0
        step_started=$CI_TIMING_NOW_MS
    fi
}

step() {
    finish_step
    LANE_STEP=$1
    echo "[compile-profile] $1"
}

# run_logged STDOUT STDERR MESSAGE COMMAND...: run COMMAND with its streams in
# STDOUT and STDERR; a failure shows both and fails with MESSAGE.
run_logged() {
    _rl_out=$1
    _rl_err=$2
    _rl_msg=$3
    shift 3
    if ! run_tracked "$@" > "$_rl_out" 2> "$_rl_err"; then
        show_failure_logs "$_rl_out" "$_rl_err"
        fail "$_rl_msg"
    fi
}

# profile_rows STDOUT STDERR [FILE] < ROWS: check FILE (default STDERR), a
# profile-enabled compiler's stderr, against one expectation per row; rows
# starting with `#` are comments. On failure show STDOUT and STDERR.
#   has TEXT | lacks TEXT          some line contains TEXT | no line does
#   lines N TEXT | lines<= N TEXT  exactly | at most N lines contain TEXT
#   c NAME OP N | l NAME OP N      the value (c) or live-delta (l) field of the
#                                  `compile-profile|NAME|...` rows: `=` and
#                                  `>=` hold for some row, `<=` for the first
#                                  row, `all=` for every row (at least one)
#   sum NAME = TERM + TERM...      the first NAME row's value equals the sum
#                                  of TERMs: counter names (their first row's
#                                  value) or integers; a missing counter fails
profile_rows() {
    _pr_file=${PROFILE_ROWS_FILE:-$WORKDIR/profile-rows.txt}
    cat > "$_pr_file"
    if ! awk -F'|' -v rows="$_pr_file" '
        BEGIN {
            while ((getline line < rows) > 0) {
                if (line ~ /^[[:space:]]*(#|$)/) continue
                nw = split(line, w, " ")
                spec[++n] = line
                kind[n] = w[1]
                if (w[1] == "has" || w[1] == "lacks") {
                    text[n] = substr(line, length(w[1]) + 2)
                } else if (w[1] == "lines" || w[1] == "lines<=") {
                    want[n] = w[2] + 0
                    text[n] = substr(line, length(w[1]) + length(w[2]) + 3)
                } else if (w[1] == "c" || w[1] == "l") {
                    name[n] = w[2]
                    op[n] = w[3]
                    want[n] = w[4] + 0
                } else if (w[1] == "sum" && w[3] == "=") {
                    terms[n] = w[2]
                    for (j = 4; j <= nw; j += 2) terms[n] = terms[n] " " w[j]
                    for (j = 2; j <= nw; j += 2) if (w[j] !~ /^-?[0-9]+$/) named[w[j]] = 1
                } else {
                    print "malformed profile row: " line > "/dev/stderr"
                    failed = 1
                }
            }
        }
        $1 == "compile-profile" && ($2 in named) && !($2 in value) { value[$2] = $3 + 0 }
        {
            for (i = 1; i <= n; i++) {
                if (kind[i] == "sum") continue
                if (kind[i] == "c" || kind[i] == "l") {
                    if ($1 != "compile-profile" || $2 != name[i]) continue
                    v = (kind[i] == "c" ? $3 : $5) + 0
                    if (!seen[i]++) first[i] = v
                    if (v == want[i]) eq[i] = 1
                    if (v >= want[i]) ge[i] = 1
                    if (v != want[i]) ne[i] = 1
                } else if (index($0, text[i])) {
                    hits[i]++
                }
            }
        }
        END {
            for (i = 1; i <= n; i++) {
                if (kind[i] == "has") ok = hits[i] > 0
                else if (kind[i] == "lacks") ok = hits[i] == 0
                else if (kind[i] == "lines") ok = hits[i] + 0 == want[i]
                else if (kind[i] == "lines<=") ok = hits[i] + 0 <= want[i]
                else if (kind[i] == "sum") {
                    nt = split(terms[i], t, " ")
                    ok = 1
                    total = 0
                    for (j = 1; j <= nt; j++) {
                        if (t[j] ~ /^-?[0-9]+$/) v = t[j] + 0
                        else if (t[j] in value) v = value[t[j]]
                        else { ok = 0; v = 0 }
                        if (j == 1) lhs = v; else total += v
                    }
                    ok = ok && lhs == total
                } else if (op[i] == "=") ok = eq[i]
                else if (op[i] == ">=") ok = ge[i]
                else if (op[i] == "<=") ok = seen[i] && first[i] <= want[i]
                else if (op[i] == "all=") ok = seen[i] && !ne[i]
                else ok = 0
                if (!ok) {
                    print "profile row failed: " spec[i] > "/dev/stderr"
                    failed = 1
                }
            }
            exit failed ? 1 : 0
        }
    ' "${3:-$2}"; then
        show_failure_logs "$1" "$2"
        fail "compile-profile expectations failed for ${3:-$2}"
    fi
}

assert_profile_total_peak_covers_live_in() {
    _file=$1
    _stdout=$2
    _stderr=$3
    if ! awk -F'|' '
        $1 == "compile-profile" && $2 == "total" {
            found = 1
            if (($6 + 0) < ($5 + 0)) bad = 1
        }
        END { exit found && !bad ? 0 : 1 }
    ' "$_file"; then
        show_failure_logs "$_stdout" "$_stderr"
        fail "compile-wide peak must cover the final live allocation delta"
    fi
}


case "${TYPELISP_COMPILE_PROFILE_EMBEDDED_TLCI_REUSE:-0}" in
    0)
        echo "[compile-profile] build embedded stdlib tlci input"
        scripts/build-embedded-stdlib-tlci.sh \
            "$COMPILER" target/embedded-stdlib-tlci/stdlib.tlci "$NL_HOST_OS"
        ;;
    1)
        echo "[compile-profile] reuse validated embedded stdlib tlci input"
        for reuse_file in \
            target/embedded-stdlib-tlci/stdlib.tlci \
            target/embedded-stdlib-tlci/stdlib.tlci.tlch \
            target/embedded-stdlib-tlci/stdlib.tlci.obj \
            target/embedded-stdlib-tlci/stdlib.tlci.runtime \
            target/embedded-stdlib-tlci/modules.txt \
            "target/embedded-stdlib-tlci/prelude-surface-$NL_HOST_OS.rodata" \
            target/embedded-stdlib-tlci/source-hash.txt; do
            [ -s "$reuse_file" ] || \
                fail "validated embedded tlci handoff is missing: $reuse_file"
        done
        ;;
    *)
        fail "TYPELISP_COMPILE_PROFILE_EMBEDDED_TLCI_REUSE must be 0 or 1"
        ;;
esac
if PRODUCER_IDENTITY=$($COMPILER --producer-identity 2>/dev/null); then
    :
else
    # The published transition seed predates the dedicated command but reports
    # the same exact revision as the second field of its version line.
    PRODUCER_IDENTITY=$($COMPILER --version 2>/dev/null |
        awk 'NR == 1 && $1 == "typelisp" { print $2 }')
fi
if ! printf '%s\n' "$PRODUCER_IDENTITY" | grep -Eq '^[0-9a-f]{40}$'; then
    fail "compiler reported malformed producer identity: $PRODUCER_IDENTITY"
fi
mkdir -p target/build-stage0
COMPILER_COMMIT=$("$COMPILER" --version | awk 'NR == 1 && $1 == "typelisp" { print $2 }')
printf '%s\n' "$COMPILER_COMMIT" | grep -Eq '^[0-9a-f]{40}$' ||
    fail "compiler reported malformed commit: $COMPILER_COMMIT"
printf '%s' "$COMPILER_COMMIT" > target/build-stage0/git-hash.txt
printf '%s' "$PRODUCER_IDENTITY" > target/build-stage0/tree-hash.txt

ACTIVE_BG_PIDS=
WORKER_CHILD_PID=
cleanup_bg_pids() {
    for _bg_pid in $ACTIVE_BG_PIDS; do
        native_kill "$_bg_pid" 2>/dev/null || true
    done
    if [ -n "$WORKER_CHILD_PID" ]; then
        native_kill "$WORKER_CHILD_PID" 2>/dev/null || true
    fi
    for _bg_pid in $ACTIVE_BG_PIDS; do
        wait "$_bg_pid" 2>/dev/null || true
    done
    if [ -n "$WORKER_CHILD_PID" ]; then
        wait "$WORKER_CHILD_PID" 2>/dev/null || true
    fi
    ACTIVE_BG_PIDS=
    WORKER_CHILD_PID=
}
trap 'cleanup_bg_pids' EXIT
trap 'trap "" HUP INT TERM; cleanup_bg_pids; exit 1' HUP INT TERM

cleanup_worker_child() {
    if [ -n "$WORKER_CHILD_PID" ]; then
        native_kill "$WORKER_CHILD_PID" 2>/dev/null || true
        wait "$WORKER_CHILD_PID" 2>/dev/null || true
        WORKER_CHILD_PID=
    fi
}
init_worker_traps() {
    ACTIVE_BG_PIDS=
    WORKER_CHILD_PID=
    trap 'cleanup_worker_child' EXIT
    trap 'trap "" HUP INT TERM; cleanup_worker_child; exit 1' HUP INT TERM
}
run_tracked() {
    _rt_rc=0
    "$@" &
    WORKER_CHILD_PID=$!
    wait "$WORKER_CHILD_PID" || _rt_rc=$?
    WORKER_CHILD_PID=
    return "$_rt_rc"
}
run_tracked_in() {
    _rti_dir=$1
    shift
    _rt_rc=0
    (
        cd "$_rti_dir" &&
        exec "$@"
    ) &
    WORKER_CHILD_PID=$!
    wait "$WORKER_CHILD_PID" || _rt_rc=$?
    WORKER_CHILD_PID=
    return "$_rt_rc"
}

# build_profile_cli COMPILER LABEL SOURCE ASM OBJ BIN STDOUT STDERR ARGS...:
# build a harness CLI with its original cfgs and roots. The Windows batch
# plan can hand the same linker a COFF object without writing/reading assembly.
build_profile_cli() {
    _pc_compiler=$1
    _pc_label=$2
    _pc_source=$3
    _pc_asm=$4
    _pc_obj=$5
    _pc_bin=$6
    _pc_out=$7
    _pc_err=$8
    shift 8
    step "compile $_pc_label"
    if [ "$NL_HOST_OS" = windows ]; then
        _pc_batch="$_pc_asm.batch"
        _pc_plan="$_pc_asm.plan"
        printf '%s|%s|%s\n' "$(batch_path "$_pc_source")" \
            "$(batch_path "$_pc_obj")" "$(batch_path "$_pc_asm")" > "$_pc_batch"
        run_logged "$_pc_out" "$_pc_err" "$_pc_label compile failed" \
            "$_pc_compiler" compile --batch "$_pc_batch" --windows-coff-plan "$_pc_plan" \
            --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) "$@"
        awk -f scripts/validate-windows-coff-plan.awk "$_pc_batch" "$_pc_plan" \
            > "$_pc_plan.validated" || fail "$_pc_label returned an invalid COFF plan"
        IFS='|' read -r _pc_input _pc_kind _pc_selected _pc_reason _pc_object \
            _pc_assembly _pc_forced _pc_needs_archive < "$_pc_plan.validated"
        case "$_pc_kind" in
            coff-object)
                [ -s "$_pc_obj" ] && [ ! -e "$_pc_asm" ] ||
                    fail "$_pc_label did not produce only its planned COFF object"
                ;;
            assembly)
                [ -s "$_pc_asm" ] && [ ! -e "$_pc_obj" ] ||
                    fail "$_pc_label did not produce only its planned assembly"
                if ! assemble_compiler_output "$_pc_compiler" "$_pc_label" "$_pc_asm" "$_pc_obj" \
                    >> "$_pc_out" 2>> "$_pc_err"; then
                    show_failure_logs "$_pc_out" "$_pc_err"
                    fail "$_pc_label assembly failed"
                fi
                ;;
        esac
        _pc_archive=
        if [ "$_pc_needs_archive" = stdlib-archive ]; then
            _pc_archive=${TYPELISP_NATIVE_LINK_STDLIB_ARCHIVE:-}
            [ -f "$_pc_archive" ] || _pc_archive=$(native_link_resolve_stdlib_archive)
            [ -s "$_pc_archive" ] || fail "$_pc_label is missing its planned stdlib archive"
        fi
        if link_native_object "$_pc_label" "$_pc_obj" "$_pc_bin" _tl_start "$_pc_archive" \
            >> "$_pc_out" 2>> "$_pc_err"; then
            return
        fi
    else
        run_logged "$_pc_out" "$_pc_err" "$_pc_label compile failed" \
            "$_pc_compiler" compile "$_pc_source" -o "$_pc_asm" --target "$NL_BOOTSTRAP_TARGET" \
            $(native_target_cfg_args) "$@"
        if assemble_and_link "$_pc_compiler" "$_pc_label" "$_pc_asm" "$_pc_obj" "$_pc_bin" \
            >> "$_pc_out" 2>> "$_pc_err"; then
            return
        fi
    fi
    show_failure_logs "$_pc_out" "$_pc_err"
    fail "$_pc_label link failed"
}

# embedded_offsets TEXT FILE: the byte offset of every copy of TEXT in FILE.
embedded_offsets() {
    LC_ALL=C grep -aboUF -- "$1" "$2" | cut -d: -f1
}

# surface_fallback LABEL IDENTITY STALE: make the compiler that a tree whose
# identity file holds STALE instead of IDENTITY builds, and verify that its
# compile of the arithmetic fixture falls back to the source prelude. Each
# identity file reaches the compiler as one named 40-byte static array, compared
# with the embedded image's key at run time, so replacing those bytes in the
# linked profile CLI yields the stale compiler without a self-compile. No other
# data shares them, as it could with a string literal; the compiler-commit-stamp-field
# CLI case checks that. The image carries its own copy of the producer
# identity, which must stay: only the one copy outside the image is replaced.
# Assembly parity against SURFACE_SOURCE_ASM is checked after join.
surface_fallback() {
    _sf=$WORKDIR/surface-$1
    _sf_bin=$_sf-profile$NL_BIN_EXT
    _sf_image=target/embedded-stdlib-tlci/stdlib.tlci.tlch
    _sf_image_bytes=$(($(wc -c < "$_sf_image")))
    [ "${#2}" -eq 40 ] && [ "${#3}" -eq 40 ] && [ "$2" != "$3" ] ||
        fail "$1 needs two different 40-character identities: '$2' '$3'"
    _sf_literal=
    for _sf_at in $(embedded_offsets "$2" "$PROFILE_BIN"); do
        for _sf_in_image in $(embedded_offsets "$2" "$_sf_image"); do
            if [ "$_sf_at" -ge "$_sf_in_image" ] &&
                cmp -s -n "$_sf_image_bytes" -i "$((_sf_at - _sf_in_image)):0" \
                    "$PROFILE_BIN" "$_sf_image"; then
                continue 2
            fi
        done
        [ -z "$_sf_literal" ] || fail "$1: the profile CLI holds '$2' twice outside its embedded image"
        _sf_literal=$_sf_at
    done
    [ -n "$_sf_literal" ] || fail "$1: the profile CLI does not hold '$2' outside its embedded image"
    cp "$PROFILE_BIN" "$_sf_bin"
    printf '%s' "$3" | dd of="$_sf_bin" bs=1 seek="$_sf_literal" conv=notrunc 2>/dev/null
    run_logged "$_sf.stdout" "$_sf.stderr" "$1 surface fallback fixture failed" \
        "$_sf_bin" compile tests/integration/arithmetic.tl -o "$_sf.s" \
        --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args)
    profile_rows "$_sf.stdout" "$_sf.stderr" <<'ROWS'
has compile-profile-detail|prelude.source_pipeline_entries|1
has compile-profile-detail|prelude.hydrations|0
ROWS
}

MISMATCH_IDENTITY=0000000000000000000000000000000000000000

run_profile_build() {
    # The Linux gate stage2-ir-exec runs this CLI with TYPELISP_IR_EXEC set,
    # which is what switches the IR check on.
    _pb_ir_exec=
    [ "$NL_HOST_OS" = windows ] || _pb_ir_exec='--cfg ir-exec'
    build_profile_cli "$COMPILER" profile-enabled-cli src/main.tl "$PROFILE_ASM" "$PROFILE_OBJ" "$PROFILE_BIN" \
        "$BUILD_STDOUT" "$BUILD_STDERR" --stdlib-root stdlib --stdlib-root src \
        --cfg compiler-build-identity --cfg compile-profile --cfg embedded-stdlib-tlci \
        --cfg tlci-native-route-stress --cfg dependency-tlci-verification \
        $_pb_ir_exec
}

run_compiler_lane() {
    PROFILE_ROWS_FILE="$WORKDIR/profile-rows-compiler.txt"
    step "verify normal compiler has no profile output"
    run_logged "$NORMAL_CHECK_STDOUT" "$NORMAL_CHECK_STDERR" "normal fixture compile failed" \
        "$COMPILER" compile tests/integration/arithmetic.tl -o "$NORMAL_OUTPUT_ASM" \
        --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) --stdlib-root stdlib
    profile_rows "$NORMAL_CHECK_STDOUT" "$NORMAL_CHECK_STDERR" <<'ROWS'
lacks compile-profile
ROWS

    printf '%s|%s\n%s|%s\n' \
        "$(batch_path "$ROOT/tests/integration/arithmetic.tl")" "$(batch_path "$NORMAL_BATCH_ARITH")" \
        "$(batch_path "$ROOT/tests/integration/functions.tl")" "$(batch_path "$NORMAL_BATCH_FUNCTIONS")" > "$NORMAL_BATCH_LIST"
    # $PROFILE_BIN lives in $WORKDIR without a sibling sysroot while $COMPILER may
    # carry one; disable prebuilt stdlib here so the assembly parity check below
    # compares identical compilation paths.
    run_logged "$NORMAL_BATCH_STDOUT" "$NORMAL_BATCH_STDERR" "normal batch fixture failed" \
        "$COMPILER" compile --batch "$NORMAL_BATCH_LIST" --target "$NL_BOOTSTRAP_TARGET" \
        $(native_target_cfg_args) --stdlib-root stdlib --no-prebuilt-stdlib
    profile_rows "$NORMAL_BATCH_STDOUT" "$NORMAL_BATCH_STDERR" <<'ROWS'
lacks compile-batch-profile
ROWS

    step "scan scratch allocation regression"
    mkdir -p "$WORKDIR/scan-growth"
    run_tracked_in "$WORKDIR/scan-growth" \
        "$COMPILER" test "$ROOT/src/tests/scan_storage_growth.tl" \
        --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
        --cfg compile-profile --opt-level 2 --stdlib-root "$ROOT/stdlib" --stdlib-root "$ROOT/src"
}

run_comptime_host_smoke() {
    step "verify native comptime host metadata parity"
    run_logged "$COMPTIME_HOST_SMOKE_STDOUT" "$COMPTIME_HOST_SMOKE_STDERR" "native comptime host metadata smoke compile failed" \
        "$PROFILE_BIN" compile src/tests/comptime_host_smoke.tl \
        -o "$COMPTIME_HOST_SMOKE_ASM" --target "$NL_BOOTSTRAP_TARGET" \
        $(native_target_cfg_args) --stdlib-root stdlib --stdlib-root src
    if ! assemble_and_link "$PROFILE_BIN" \
        comptime-host-smoke \
        "$COMPTIME_HOST_SMOKE_ASM" \
        "$COMPTIME_HOST_SMOKE_OBJ" \
        "$COMPTIME_HOST_SMOKE_BIN" \
        >> "$COMPTIME_HOST_SMOKE_STDOUT" 2>> "$COMPTIME_HOST_SMOKE_STDERR"; then
        show_failure_logs "$COMPTIME_HOST_SMOKE_STDOUT" "$COMPTIME_HOST_SMOKE_STDERR"
        fail "native comptime host metadata smoke link failed"
    fi
    COMPTIME_HOST_SMOKE_STATUS=0
    run_tracked "$COMPTIME_HOST_SMOKE_BIN" \
        >> "$COMPTIME_HOST_SMOKE_STDOUT" 2>> "$COMPTIME_HOST_SMOKE_STDERR" || COMPTIME_HOST_SMOKE_STATUS=$?
    if [ "$COMPTIME_HOST_SMOKE_STATUS" -ne 42 ]; then
        show_failure_logs "$COMPTIME_HOST_SMOKE_STDOUT" "$COMPTIME_HOST_SMOKE_STDERR"
        fail "native comptime host metadata smoke expected exit 42, got $COMPTIME_HOST_SMOKE_STATUS"
    fi
}

run_profile_fixtures_a() {
    PROFILE_ROWS_FILE="$WORKDIR/profile-rows-a.txt"
    # This also compiles the extracted poison-name helpers of the dotted-constructor
    # cache.
    step "verify dense macro profile storage and helper layout"
    run_logged "$WORKDIR/typecheck-smoke.stdout" "$WORKDIR/typecheck-smoke.stderr" "dense macro profile storage smoke failed" \
        "$PROFILE_BIN" run src/tests/compiler_typecheck_smoke.tl \
        --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) --stdlib-root stdlib \
        --stdlib-root src --cfg compile-profile --cfg test

    step "verify package-test native structural equality"
    run_logged "$BUILD_CLI_TEST_STDOUT" "$BUILD_CLI_TEST_STDERR" "profile package-test native structural equality failed" \
        "$PROFILE_BIN" test --check src/build_cli_core_tests.tl --target "$NL_BOOTSTRAP_TARGET" \
        --stdlib-root stdlib --stdlib-root src

    step "verify hydrated prelude bypass and source parity"
    run_logged "$SURFACE_HYDRATED_STDOUT" "$SURFACE_HYDRATED_STDERR" "hydrated prelude profile fixture failed" \
        "$PROFILE_BIN" compile tests/integration/arithmetic.tl -o "$SURFACE_HYDRATED_ASM" \
        --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args)
    profile_rows "$SURFACE_HYDRATED_STDOUT" "$SURFACE_HYDRATED_STDERR" <<'ROWS'
has compile-profile-detail|prelude.source_pipeline_entries|0
has compile-profile-detail|prelude.hydrations|1
ROWS
    run_logged "$SURFACE_SOURCE_STDOUT" "$SURFACE_SOURCE_STDERR" "source prelude parity fixture failed" \
        "$PROFILE_BIN" compile tests/integration/arithmetic.tl -o "$SURFACE_SOURCE_ASM" \
        --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) --stdlib-root stdlib
    profile_rows "$SURFACE_SOURCE_STDOUT" "$SURFACE_SOURCE_STDERR" <<'ROWS'
has compile-profile-detail|prelude.source_pipeline_entries|1
has compile-profile-detail|prelude.hydrations|0
ROWS
    cmp "$SURFACE_HYDRATED_ASM" "$SURFACE_SOURCE_ASM" >/dev/null ||
        fail "hydrated prelude assembly differs from source prelude output"

step "smoke compile macro detach and pool-prepare fixtures"
run_logged "$DETACH_NOCHANGE_STDOUT" "$DETACH_NOCHANGE_STDERR" "macro detach no-change fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/compile_profile_macro_detach_unchanged.tl \
    -o "$DETACH_NOCHANGE_ASM" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
    --stdlib-root stdlib
profile_rows "$DETACH_NOCHANGE_STDOUT" "$DETACH_NOCHANGE_STDERR" <<'ROWS'
has compile-profile|total|
ROWS

run_logged "$DETACH_CHANGED_STDOUT" "$DETACH_CHANGED_STDERR" "macro detach changed fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/compile_profile_macro_detail.tl \
    -o "$DETACH_CHANGED_ASM" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
    --stdlib-root stdlib
profile_rows "$DETACH_CHANGED_STDOUT" "$DETACH_CHANGED_STDERR" <<'ROWS'
has compile-profile|total|
ROWS

run_logged "$POOL_PREPARE_STDOUT" "$POOL_PREPARE_STDERR" "profiled macro pool preparation fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_macro_pool_prepare.tl \
    --stdlib-root . --stdlib-root stdlib
profile_rows "$POOL_PREPARE_STDOUT" "$POOL_PREPARE_STDERR" <<'ROWS'
has compile-profile|check.typecheck|
ROWS

run_logged "$MODULE_VIEW_STDOUT" "$MODULE_VIEW_STDERR" "profiled module view release fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/compile_profile_module_view_release.tl \
    -o "$MODULE_VIEW_ASM" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
    --stdlib-root . --stdlib-root stdlib --stdlib-root tests/integration
profile_rows "$MODULE_VIEW_STDOUT" "$MODULE_VIEW_STDERR" <<'ROWS'
has compile-profile|total|
ROWS

step "verify compile-wide peak survives nested reset"
run_logged "$PEAK_RESET_STDOUT" "$PEAK_RESET_STDERR" "compile-wide nested peak reset fixture failed" \
    "$PROFILE_BIN" run tests/integration/compile_profile_nested_peak_reset.tl \
    --cfg compile-profile --stdlib-root . --stdlib-root stdlib --stdlib-root src

step "verify nested child job peak and one run total"
# The enclosing job notes its peak before the child starts; the child's own
# cells absorb its phase resets, so the parent's peak covers the child's.
run_logged "$NESTED_CHILD_STDOUT" "$NESTED_CHILD_STDERR" "nested child job peak fixture failed" \
    "$PROFILE_BIN" run tests/integration/compile_profile_nested_child_peak.tl \
    --cfg compile-profile --stdlib-root . --stdlib-root stdlib --stdlib-root src
# `run` compiles its source as one source-tool job with one total row (#11220).
profile_rows "$NESTED_CHILD_STDOUT" "$NESTED_CHILD_STDERR" <<'ROWS'
lines 1 compile-profile|total|
ROWS
assert_profile_total_peak_covers_live_in \
    "$NESTED_CHILD_STDERR" \
    "$NESTED_CHILD_STDOUT" \
    "$NESTED_CHILD_STDERR"

step "verify one total row per REPL source-tool compile"
# Two evaluated lines compile two source-tool jobs; the declaration only
# typechecks.
printf '%s\n' '(+ 1 2)' '(define answer : i64 42)' '(* answer 2)' .exit \
    > "$REPL_TOTAL_INPUT"
run_logged "$REPL_TOTAL_STDOUT" "$REPL_TOTAL_STDERR" "profiled REPL session failed" \
    sh -c 'exec "$0" repl < "$1"' "$PROFILE_BIN" "$REPL_TOTAL_INPUT"
grep -qx 'tl> 3' "$REPL_TOTAL_STDOUT" && grep -q '^tl> tl> 84$' "$REPL_TOTAL_STDOUT" || {
    show_failure_logs "$REPL_TOTAL_STDOUT" "$REPL_TOTAL_STDERR"
    fail "profiled REPL session printed unexpected results"
}
profile_rows "$REPL_TOTAL_STDOUT" "$REPL_TOTAL_STDERR" <<'ROWS'
lines 2 compile-profile|total|
ROWS
assert_profile_total_peak_covers_live_in \
    "$REPL_TOTAL_STDERR" \
    "$REPL_TOTAL_STDOUT" \
    "$REPL_TOTAL_STDERR"

step "verify zeroed array allocation counts"
run_logged "$WORKDIR/make-array.stdout" "$WORKDIR/make-array.stderr" "zeroed array allocation count fixture failed" \
    "$PROFILE_BIN" run tests/integration/make_array_allocation_profile.tl \
    --cfg compile-profile --stdlib-root . --stdlib-root stdlib

step "verify per-entry batch memory boundaries"
printf '%s|%s\n%s|%s\n' \
    "$(batch_path "$ROOT/tests/integration/arithmetic.tl")" "$(batch_path "$BATCH_ARITH")" \
    "$(batch_path "$ROOT/tests/integration/functions.tl")" "$(batch_path "$BATCH_FUNCTIONS")" > "$BATCH_LIST"
if [ "$NL_HOST_OS" = windows ]; then
    command -v pwsh >/dev/null 2>&1 || fail "pwsh is required for Windows batch memory telemetry"
    # The target selects the same Windows aliases as native_target_cfg_args.
    # The sampler resolves the same explicit stdlib root to an absolute path.
    run_logged "$WORKDIR/windows-memory.stdout" "$WORKDIR/windows-memory.stderr" \
        "Windows batch memory sampler failed" \
        pwsh -NoProfile -File scripts/measure-compile-batch-memory.ps1 \
        -Compiler "$PROFILE_BIN" -Batch "$BATCH_LIST" -OutputDir "$WINDOWS_MEMORY_DIR" \
        -Target "$NL_BOOTSTRAP_TARGET" -StdlibRoot stdlib
    windows_memory_rows=$(awk 'NR > 1 { rows++ } END { print rows + 0 }' \
        "$WINDOWS_MEMORY_DIR/memory.tsv")
    [ "$windows_memory_rows" -eq 12 ] ||
        fail "Windows batch memory sampler expected 12 rows, got $windows_memory_rows"
    cp "$WINDOWS_MEMORY_DIR/stdout.log" "$BATCH_STDOUT"
    # StreamWriter uses Windows CRLF, while the schema asserts exact fields.
    awk '{ sub(/\r$/, ""); print }' "$WINDOWS_MEMORY_DIR/stderr.log" > "$BATCH_STDERR"
else
    run_logged "$BATCH_STDOUT" "$BATCH_STDERR" "profile batch fixture failed" \
        "$PROFILE_BIN" compile --batch "$BATCH_LIST" --target "$NL_BOOTSTRAP_TARGET" \
        $(native_target_cfg_args) --stdlib-root stdlib
fi
assert_batch_memory_boundaries() {
profile_rows "$1" "$2" <<'ROWS'
lines 1 compile-batch-profile|entry_ordinal|marker|
lines 1 compile-batch-profile|0|entry-start|
lines 1 compile-batch-profile|0|emit-complete|
lines 1 compile-batch-profile|0|owned-pool-release|
lines 1 compile-batch-profile|0|intern-session-cleanup|
lines 1 compile-batch-profile|0|lower-cleanup|
lines 1 compile-batch-profile|0|scratch-destroy-steady|
lines 1 compile-batch-profile|1|entry-start|
lines 1 compile-batch-profile|1|emit-complete|
lines 1 compile-batch-profile|1|owned-pool-release|
lines 1 compile-batch-profile|1|intern-session-cleanup|
lines 1 compile-batch-profile|1|lower-cleanup|
lines 1 compile-batch-profile|1|scratch-destroy-steady|
ROWS
if ! awk -F'|' '
    $1 == "compile-batch-profile" && $2 != "entry_ordinal" {
        if (NF != 9 || $2 !~ /^[0-9]+$/ || $4 !~ /^-?[0-9]+$/ ||
            $5 !~ /^-?[0-9]+$/ || $6 !~ /^-?[0-9]+$/ ||
            $7 !~ /^-?[0-9]+$/ || $8 !~ /^-?[0-9]+$/ ||
            $9 !~ /^-?[0-9]+$/) bad = 1
        rows++
    }
    END { exit rows == 12 && !bad ? 0 : 1 }
' "$2"; then
    show_failure_logs "$1" "$2"
    fail "batch profile rows do not match the stable nine-field schema"
fi
}
assert_batch_memory_boundaries "$BATCH_STDOUT" "$BATCH_STDERR"

step "verify COFF batch plan memory boundaries"
COFF_BATCH_LIST="$WORKDIR/profile-coff-batch.txt"
COFF_BATCH_PLAN="$WORKDIR/profile-coff-batch.plan"
COFF_BATCH_STDOUT="$WORKDIR/profile-coff-batch.stdout"
COFF_BATCH_STDERR="$WORKDIR/profile-coff-batch.stderr"
: > "$COFF_BATCH_LIST"
: > "$COFF_BATCH_PLAN.expected"
for coff_fixture in tests/integration/arithmetic.tl tests/integration/functions.tl; do
    coff_name=$(basename "$coff_fixture" .tl)
    coff_source=$(batch_path "$ROOT/$coff_fixture")
    coff_object=$(batch_path "$WORKDIR/profile-coff-$coff_name.obj")
    coff_assembly=$(batch_path "$WORKDIR/profile-coff-$coff_name.s")
    printf '%s|%s|%s\n' "$coff_source" "$coff_object" "$coff_assembly" >> "$COFF_BATCH_LIST"
    printf '%s|coff-object|%s|none|none\n' "$coff_source" "$coff_object" >> "$COFF_BATCH_PLAN.expected"
done
run_logged "$COFF_BATCH_STDOUT" "$COFF_BATCH_STDERR" "profile COFF batch fixture failed" \
    "$PROFILE_BIN" compile --batch "$COFF_BATCH_LIST" --windows-coff-plan "$COFF_BATCH_PLAN" \
    --target windows-x86_64 --cfg windows --cfg target-windows --cfg os-windows \
    --no-prebuilt-stdlib --stdlib-root stdlib
assert_batch_memory_boundaries "$COFF_BATCH_STDOUT" "$COFF_BATCH_STDERR"
cmp "$COFF_BATCH_PLAN.expected" "$COFF_BATCH_PLAN" ||
    fail "profile COFF batch did not exercise two object rows"
if ! run_tracked "$PROFILE_BIN" compile tests/integration/arithmetic.tl \
    -o "$BATCH_SINGLE_ARITH" --target "$NL_BOOTSTRAP_TARGET" \
    $(native_target_cfg_args) --stdlib-root stdlib \
    > "$BATCH_SINGLE_STDOUT" 2> "$BATCH_SINGLE_STDERR" ||
   ! run_tracked "$PROFILE_BIN" compile tests/integration/functions.tl \
    -o "$BATCH_SINGLE_FUNCTIONS" --target "$NL_BOOTSTRAP_TARGET" \
    $(native_target_cfg_args) --stdlib-root stdlib \
    >> "$BATCH_SINGLE_STDOUT" 2>> "$BATCH_SINGLE_STDERR"; then
    show_failure_logs "$BATCH_SINGLE_STDOUT" "$BATCH_SINGLE_STDERR"
    fail "profile single-entry parity fixture failed"
fi
cmp "$BATCH_ARITH" "$BATCH_SINGLE_ARITH" >/dev/null ||
    fail "profile batch arithmetic assembly differs from one-entry output"
cmp "$BATCH_FUNCTIONS" "$BATCH_SINGLE_FUNCTIONS" >/dev/null ||
    fail "profile batch functions assembly differs from one-entry output"

step "verify failed-entry marker and diagnostic attribution"
printf '%s|%s\n%s|%s\n' \
    "$(batch_path "$ROOT/tests/integration/arithmetic.tl")" "$(batch_path "$FAILED_BATCH_FIRST")" \
    "$(batch_path "$ROOT/tests/integration/functions.tl")" "$(batch_path "$FAILED_BATCH_SECOND")" > "$FAILED_BATCH_LIST"
if run_tracked "$PROFILE_BIN" compile --batch "$FAILED_BATCH_LIST" \
    --target "$NL_BOOTSTRAP_TARGET" \
    $(native_target_cfg_args) \
    --stdlib-root stdlib \
    > "$FAILED_BATCH_STDOUT" 2> "$FAILED_BATCH_STDERR"; then
    show_failure_logs "$FAILED_BATCH_STDOUT" "$FAILED_BATCH_STDERR"
    fail "profile batch with invalid second entry unexpectedly passed"
fi
profile_rows "$FAILED_BATCH_STDOUT" "$FAILED_BATCH_STDERR" <<'ROWS'
has compile: batch source failed:
has functions.tl
lines 1 compile-batch-profile|1|emit-complete|
ROWS
if ! grep '^compile-batch-profile|1|emit-complete|' "$FAILED_BATCH_STDERR" >/dev/null; then
    show_failure_logs "$FAILED_BATCH_STDOUT" "$FAILED_BATCH_STDERR"
    fail "failed-entry emit marker was not independently parseable"
fi
cmp "$FAILED_BATCH_FIRST" "$BATCH_ARITH" >/dev/null ||
    fail "successful output before failed batch entry changed"

    expected_heavy_sources='compiler_typecheck_smoke|src/tests/compiler_typecheck_smoke.tl
compiler_lower_smoke|src/tests/compiler_lower_smoke.tl
compiler_backend_smoke|src/tests/compiler_backend_smoke.tl
doc_test_smoke|src/tests/doc_test_smoke.tl
compiler_driver_pic_smoke|src/tests/compiler_driver_pic_smoke.tl'
    actual_heavy_sources=$(scripts/measure-heavy-closure-profile.sh --list)
    if [ "$actual_heavy_sources" != "$expected_heavy_sources" ]; then
        fail "heavy-closure harness source list changed"
    fi
}

run_summary_checks() {
    step "verify compact summary schema"
    run_logged "$SUMMARY_CHECK_STDOUT" "$SUMMARY_CHECK_STDERR" "compact-summary fixture compile failed" \
        "$SUMMARY_BIN" compile tests/integration/arithmetic.tl -o "$SUMMARY_OUTPUT_ASM" \
        --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) --stdlib-root stdlib
    profile_rows "$SUMMARY_CHECK_STDOUT" "$SUMMARY_CHECK_STDERR" <<'ROWS'
has compile-profile-summary|scope|kind|rank|name|elapsed_ms|calls
has compile-profile-summary|optimizer|pass|
has compile-profile-summary|optimizer|pass|0|<remainder>|
has compile-profile-summary|optimizer|function|
has compile-profile-summary|optimizer|function|0|<remainder>|
has compile-profile-summary|optimizer|module|
has compile-profile-summary|optimizer|module|0|<remainder>|
has compile-profile-summary|backend|module|
has compile-profile-summary|backend|module|0|<remainder>|
has compile-profile|total|
lacks compile-profile-detail|
ROWS
    if ! awk -F'|' '
        $1 == "compile-profile-summary" && $2 != "scope" {
            key = $2 "|" $3
            if ($4 != 0 && $4 != previous[key] + 1) bad = 1
            if ($4 != 0) previous[key] = $4
        }
        END { exit bad ? 1 : 0 }
    ' "$SUMMARY_CHECK_STDERR"; then
        fail "compact summary ranks are not stable ascending rows"
    fi
}

run_selfhost_probe() {
    # Build the compact-summary CLI with the profile compiler and verify its
    # compile-wide profile total row is well-formed.
    build_profile_cli "$PROFILE_BIN" compact-summary-cli src/main.tl \
        "$SUMMARY_ASM" "$SUMMARY_OBJ" "$SUMMARY_BIN" \
        "$SELFHOST_STDOUT" "$SELFHOST_STDERR" --stdlib-root stdlib --stdlib-root src \
        --cfg compile-profile --cfg compile-profile-summary
    step "selfhost compile-profile smoke check"
    assert_profile_total_peak_covers_live_in \
        "$SELFHOST_STDERR" \
        "$SELFHOST_STDOUT" \
        "$SELFHOST_STDERR"
}

run_surface_lane() {
    PROFILE_ROWS_FILE="$WORKDIR/profile-rows-surface.txt"
    step "verify source-mismatched surface fallback"
    surface_fallback source-mismatch \
        "$(cat target/embedded-stdlib-tlci/source-hash.txt)" "$MISMATCH_IDENTITY"
    step "verify producer-compiler-mismatched surface fallback"
    surface_fallback producer-mismatch "$PRODUCER_IDENTITY" "$MISMATCH_IDENTITY"
    run_selfhost_probe
    run_summary_checks
}

run_profile_fixtures_b() {
    PROFILE_ROWS_FILE="$WORKDIR/profile-rows-b.txt"
    step "smoke compile alias, string concat, and specialization fixtures"
ALIAS_VIEW_ASM="$WORKDIR/profile-alias-view.s"
ALIAS_VIEW_STDOUT="$WORKDIR/profile-alias-view.stdout"
ALIAS_VIEW_STDERR="$WORKDIR/profile-alias-view.stderr"
run_logged "$ALIAS_VIEW_STDOUT" "$ALIAS_VIEW_STDERR" "profiled alias-module fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/generated_import_alias_scopes.tl \
    -o "$ALIAS_VIEW_ASM" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
    --stdlib-root tests/integration --stdlib-root stdlib --opt-level 1
profile_rows "$ALIAS_VIEW_STDOUT" "$ALIAS_VIEW_STDERR" <<'ROWS'
has compile-profile|total|
ROWS

run_logged "$CONCAT_STDOUT" "$CONCAT_STDERR" "profiled deep string concat fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/string_concat_deep.tl -o "$CONCAT_ASM" \
    --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) --stdlib-root . \
    --stdlib-root stdlib --opt-level 0
profile_rows "$CONCAT_STDOUT" "$CONCAT_STDERR" <<'ROWS'
has compile-profile|total|
ROWS

run_logged "$SPECIALIZATION_STDOUT" "$SPECIALIZATION_STDERR" "profiled specialization fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/comptime_type_specialization.tl \
    -o "$SPECIALIZATION_ASM" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
    --stdlib-root . --stdlib-root stdlib
profile_rows "$SPECIALIZATION_STDOUT" "$SPECIALIZATION_STDERR" <<'ROWS'
has compile-profile|total|
ROWS

DISCARDED_PROBE_SRC="$WORKDIR/discarded-probe.tl"
DISCARDED_PROBE_STDOUT="$WORKDIR/discarded-probe.stdout"
DISCARDED_PROBE_STDERR="$WORKDIR/discarded-probe.stderr"
cat > "$DISCARDED_PROBE_SRC" <<'FIXTURE'
(import stdlib.io)

(define (main) : i64
  (let
    [count : i64 42]
    (begin
      (io.print-format "{}" count)
      (io.println "")
      0)))
FIXTURE
# A recoverable parse error per form. Loading finishes, but the root must
# return before typechecking even the declarations parsed before the limit.
budget_source="$WORKDIR/parse-budget.tl"
printf '%s\n' '(define (unchecked) : i64 missing)' > "$budget_source"
awk 'BEGIN { for (i = 0; i < 60; i++) print "(define)" }' >> "$budget_source"
budget_status=0
run_tracked "$PROFILE_BIN" check "$budget_source" --stdlib-root . --stdlib-root stdlib \
    > "$CHECK_STDOUT" 2> "$CHECK_STDERR" || budget_status=$?
[ "$budget_status" -eq 1 ] || fail "expected parse budget check to exit 1, got $budget_status"
profile_rows "$CHECK_STDOUT" "$CHECK_STDERR" <<'ROWS'
lines 1 error[E0900]
has compile-profile|check.load|
lacks compile-profile|check.typecheck|
ROWS

# A spent typecheck budget reports errors cleanly in every compiling command.
step "--max-errors stops the typecheck producer in every compiling command"
budget_dir="$WORKDIR/typecheck-budget"
rm -rf "$budget_dir"
mkdir -p "$budget_dir/pkg/src"
awk 'BEGIN { for (i = 0; i < 60; i++) printf "(define (f%d [v : i64]) : i64\n  (+ v missing_%d))\n", i, i; print "(define (main) : i64\n  0)" }' \
    > "$budget_dir/t60.tl"
cp "$budget_dir/t60.tl" "$budget_dir/pkg/src/main.tl"
printf '(package (name "budget") (version "0.1.0") (kind "bin") (entry "src/main.tl"))\n' > "$budget_dir/pkg/typelisp.pkg"
budget_src="$(batch_path "$budget_dir/t60.tl")"
printf '%s|%s\n' "$budget_src" "$(batch_path "$budget_dir/b1.s")" "$budget_src" "$(batch_path "$budget_dir/b2.s")" > "$budget_dir/compile-batch.txt"
printf '%s\n' "$budget_src" "$budget_src" > "$budget_dir/test-batch.txt"
{
    printf ';# Example.\n;#\n;# ```typelisp\n'
    awk 'BEGIN { for (i = 0; i < 60; i++) printf ";# (define (f%d [v : i64]) : i64 (+ v missing_%d))\n", i, i }'
    printf ';# ```\n(define (main) : i64\n  0)\n'
} > "$budget_dir/doc.tl"
for budget_command in \
    "check t60.tl" \
    "compile t60.tl -o $budget_dir/out.s" \
    "compile --batch $budget_dir/compile-batch.txt" \
    "build t60.tl -o $budget_dir/out$NL_BIN_EXT" \
    "run t60.tl" \
    "test --check t60.tl" \
    "test --check --batch $budget_dir/test-batch.txt" \
    "doc --test doc.tl" \
    "lint t60.tl" \
    "build --manifest-path $budget_dir/pkg/typelisp.pkg"; do
    echo "[compile-profile]   $budget_command --max-errors 2"
    # shellcheck disable=SC2086 # The command row is a word list.
    budget_status=0
    run_tracked_in "$budget_dir" "$PROFILE_BIN" $budget_command --max-errors 2 --stdlib-root "$ROOT" --stdlib-root "$ROOT/stdlib" \
        > "$CHECK_STDOUT" 2> "$CHECK_STDERR" || budget_status=$?
    # Lint reports typecheck errors without failing; every other command fails.
    case $budget_command in
        lint*)
            profile_rows "$CHECK_STDOUT" "$CHECK_STDERR" <<'ROWS'
has compile-profile|check.typecheck|
ROWS
            ;;
        *)
            [ "$budget_status" -ne 0 ] || fail "expected '$budget_command --max-errors 2' to fail"
            profile_rows "$CHECK_STDOUT" "$CHECK_STDERR" <<'ROWS'
has error[
ROWS
            ;;
    esac
done

step "check discarded operand probe and macro detail fixture"
run_logged "$DISCARDED_PROBE_STDOUT" "$DISCARDED_PROBE_STDERR" "discarded operand probe fixture check failed" \
    "$PROFILE_BIN" check "$DISCARDED_PROBE_SRC" --stdlib-root . --stdlib-root stdlib
profile_rows "$DISCARDED_PROBE_STDOUT" "$DISCARDED_PROBE_STDERR" <<'ROWS'
has compile-profile|check.typecheck|
ROWS

run_logged "$CHECK_STDOUT" "$CHECK_STDERR" "profiled fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_macro_detail.tl \
    --stdlib-root . --stdlib-root stdlib
profile_rows "$CHECK_STDOUT" "$CHECK_STDERR" <<'ROWS'
has compile-profile|check.typecheck|
has compile-profile-detail|typecheck.macro_expand|
ROWS

step "verify embedded stdlib tlci routing and differential output"
mkdir -p "$STDLIB_TLCI_DIR"
if ! run_tracked_in "$STDLIB_TLCI_DIR" \
    "$PROFILE_BIN" compile "$ROOT/tests/integration/array_qualified_macros.tl" \
    -o "$STDLIB_TLCI_EMBEDDED_ASM" \
    --target "$NL_BOOTSTRAP_TARGET" \
    $(native_target_cfg_args) \
    > "$STDLIB_TLCI_EMBEDDED_STDOUT" 2> "$STDLIB_TLCI_EMBEDDED_STDERR"; then
    show_failure_logs "$STDLIB_TLCI_EMBEDDED_STDOUT" "$STDLIB_TLCI_EMBEDDED_STDERR"
    fail "embedded stdlib tlci routing fixture compile failed"
fi
if ! run_tracked_in "$STDLIB_TLCI_DIR" \
    "$PROFILE_BIN" compile "$ROOT/tests/integration/array_qualified_macros.tl" \
    -o "$STDLIB_TLCI_SOURCE_ASM" \
    --target "$NL_BOOTSTRAP_TARGET" \
    $(native_target_cfg_args) \
    --stdlib-root "$ROOT/stdlib" \
    > "$STDLIB_TLCI_SOURCE_STDOUT" 2> "$STDLIB_TLCI_SOURCE_STDERR"; then
    show_failure_logs "$STDLIB_TLCI_SOURCE_STDOUT" "$STDLIB_TLCI_SOURCE_STDERR"
    fail "source stdlib routing fixture compile failed"
fi
profile_rows "$STDLIB_TLCI_EMBEDDED_STDOUT" "$STDLIB_TLCI_EMBEDDED_STDERR" <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits >= 1
c typecheck.macro.stdlib_tlci_load_failures = 0
c typecheck.macro.stdlib_tlci_native_dispatches >= 1
ROWS
# A pristine stdlib root is content-identical to the embedded payload, so
# the catalog dispatches for it too; the byte-parity requirement below is
# the contract that matters.
profile_rows "$STDLIB_TLCI_SOURCE_STDOUT" "$STDLIB_TLCI_SOURCE_STDERR" <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits >= 1
ROWS
if ! cmp -s "$STDLIB_TLCI_EMBEDDED_ASM" "$STDLIB_TLCI_SOURCE_ASM"; then
    diff -u "$STDLIB_TLCI_SOURCE_ASM" "$STDLIB_TLCI_EMBEDDED_ASM" >&2 || true
    fail "embedded and source stdlib routing changed generated assembly"
fi

# A modified stdlib root must keep every one of its modules on source
# interpretation (the catalog may never shadow user stdlib), and a
# comment-only modification must still produce byte-identical output.
step "verify modified stdlib root stands the catalog down"
STDLIB_TLCI_MODIFIED_DIR="$STDLIB_TLCI_DIR/modified-root"
STDLIB_TLCI_MODIFIED_ASM="$STDLIB_TLCI_DIR/modified.s"
STDLIB_TLCI_MODIFIED_STDOUT="$STDLIB_TLCI_DIR/modified.stdout"
STDLIB_TLCI_MODIFIED_STDERR="$STDLIB_TLCI_DIR/modified.stderr"
rm -rf "$STDLIB_TLCI_MODIFIED_DIR"
mkdir -p "$STDLIB_TLCI_MODIFIED_DIR/stdlib"
for f in "$ROOT"/stdlib/*.tl; do
    { cat "$f"; echo ";; provenance-control-comment"; } \
        > "$STDLIB_TLCI_MODIFIED_DIR/stdlib/$(basename "$f")"
done
if ! run_tracked_in "$STDLIB_TLCI_MODIFIED_DIR" \
    "$PROFILE_BIN" compile "$ROOT/tests/integration/array_qualified_macros.tl" \
    -o "$STDLIB_TLCI_MODIFIED_ASM" \
    --target "$NL_BOOTSTRAP_TARGET" \
    $(native_target_cfg_args) \
    --stdlib-root stdlib \
    > "$STDLIB_TLCI_MODIFIED_STDOUT" 2> "$STDLIB_TLCI_MODIFIED_STDERR"; then
    show_failure_logs "$STDLIB_TLCI_MODIFIED_STDOUT" "$STDLIB_TLCI_MODIFIED_STDERR"
    fail "modified stdlib routing fixture compile failed"
fi
profile_rows "$STDLIB_TLCI_MODIFIED_STDOUT" "$STDLIB_TLCI_MODIFIED_STDERR" <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
c typecheck.macro.stdlib_source_interpreted >= 1
ROWS
if ! cmp -s "$STDLIB_TLCI_EMBEDDED_ASM" "$STDLIB_TLCI_MODIFIED_ASM"; then
    diff -u "$STDLIB_TLCI_EMBEDDED_ASM" "$STDLIB_TLCI_MODIFIED_ASM" >&2 || true
    fail "comment-modified stdlib root changed generated assembly"
fi

# Route differentials: a fixture compiled through the embedded native catalog
# (from $STDLIB_TLCI_DIR) and through source interpretation of the
# comment-modified root must produce the same assembly, with the named macros
# on the native route; the image census alone cannot catch a callback that
# returns the wrong syntax. A route's outputs are
# $STDLIB_TLCI_DIR/LABEL-{embedded,interpreted}.{s,stdout,stderr}.

# route_run NAME DIR COMMAND SOURCE ARGS...: run the profile compiler's
# COMMAND on SOURCE from DIR (compile writes $STDLIB_TLCI_DIR/NAME.s); the
# status is left in route_status.
route_run() {
    _rr_out=$STDLIB_TLCI_DIR/$1
    _rr_dir=$2
    _rr_command=$3
    _rr_source=$4
    shift 4
    if [ "$_rr_command" = compile ]; then
        set -- -o "$_rr_out.s" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) "$@"
    fi
    route_status=0
    run_tracked_in "$_rr_dir" "$PROFILE_BIN" "$_rr_command" "$_rr_source" "$@" \
        > "$_rr_out.stdout" 2> "$_rr_out.stderr" || route_status=$?
}

# route_pair LABEL SOURCE: both routes compile SOURCE to the same assembly.
route_pair() {
    for _rp_route in embedded interpreted; do
        if [ "$_rp_route" = embedded ]; then
            route_run "$1-embedded" "$STDLIB_TLCI_DIR" compile "$2"
        else
            route_run "$1-interpreted" "$STDLIB_TLCI_MODIFIED_DIR" compile "$2" --stdlib-root stdlib
        fi
        [ "$route_status" -eq 0 ] || {
            show_failure_logs "$STDLIB_TLCI_DIR/$1-$_rp_route.stdout" "$STDLIB_TLCI_DIR/$1-$_rp_route.stderr"
            fail "$_rp_route $1 fixture compile failed"
        }
    done
    if ! cmp -s "$STDLIB_TLCI_DIR/$1-embedded.s" "$STDLIB_TLCI_DIR/$1-interpreted.s"; then
        diff -u "$STDLIB_TLCI_DIR/$1-interpreted.s" "$STDLIB_TLCI_DIR/$1-embedded.s" >&2 || true
        fail "native and interpreted $1 expansions differ"
    fi
}

# route_rows LABEL ROUTE < ROWS: profile_rows over one route's stderr.
route_rows() {
    profile_rows "$STDLIB_TLCI_DIR/$1-$2.stdout" "$STDLIB_TLCI_DIR/$1-$2.stderr"
}

# route_reject LABEL SOURCE: both routes reject SOURCE under `check`; the
# diagnostics without profile rows are LABEL-{embedded,interpreted}.text.
route_reject() {
    route_run "$1-embedded" "$STDLIB_TLCI_DIR" check "$2"
    [ "$route_status" -ne 0 ] || fail "embedded route accepted rejected $1 fixture"
    route_run "$1-interpreted" "$STDLIB_TLCI_MODIFIED_DIR" check "$2" --stdlib-root stdlib
    [ "$route_status" -ne 0 ] || fail "interpreted route accepted rejected $1 fixture"
    for _rj_route in embedded interpreted; do
        grep -v 'compile-profile' "$STDLIB_TLCI_DIR/$1-$_rj_route.stderr" \
            > "$STDLIB_TLCI_DIR/$1-$_rj_route.text" || true
    done
}

# route_same LABEL SUFFIX: LABEL-embedded.SUFFIX and LABEL-interpreted.SUFFIX
# are identical.
route_same() {
    if ! cmp -s "$STDLIB_TLCI_DIR/$1-embedded.$2" "$STDLIB_TLCI_DIR/$1-interpreted.$2"; then
        diff -u "$STDLIB_TLCI_DIR/$1-interpreted.$2" "$STDLIB_TLCI_DIR/$1-embedded.$2" >&2 || true
        fail "native and interpreted $1 $2 differ"
    fi
}

# route_native_exit LABEL: the embedded route's program links and exits 42.
route_native_exit() {
    _rn=$STDLIB_TLCI_DIR/$1-embedded
    if ! assemble_and_link "$PROFILE_BIN" "$1-native" "$_rn.s" "$_rn.$NL_OBJ_EXT" "$_rn$NL_BIN_EXT" \
        >> "$_rn.stdout" 2>> "$_rn.stderr"; then
        show_failure_logs "$_rn.stdout" "$_rn.stderr"
        fail "native $1 fixture link failed"
    fi
    _rn_status=0
    run_tracked "$_rn$NL_BIN_EXT" >> "$_rn.stdout" 2>> "$_rn.stderr" || _rn_status=$?
    [ "$_rn_status" -eq 42 ] || {
        show_failure_logs "$_rn.stdout" "$_rn.stderr"
        fail "native $1 fixture expected exit 42, got $_rn_status"
    }
}

# verify_residual_route LABEL SOURCE IDENTITY...: the route pair, with every
# IDENTITY expanded on the native route and no catalog miss.
verify_residual_route() {
    _vr_label=$1
    route_pair "$1" "$2"
    shift 2
    route_rows "$_vr_label" embedded <<'ROWS'
c typecheck.macro.stdlib_tlci_native_dispatches >= 1
c typecheck.macro.stdlib_tlci_catalog_misses = 0
ROWS
    route_rows "$_vr_label" interpreted <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
ROWS
    for _vr_identity do
        printf 'has %s arity=\n' "$_vr_identity"
    done | route_rows "$_vr_label" embedded
}

step "verify for residual routing differential"
verify_residual_route for-residual "$ROOT/tests/integration/for_macro.tl" \
    stdlib.core_macros/for
# `for` validates the iterator protocol before it builds syntax.
route_reject for-diagnostic "$ROOT/stdlib/tests/core_macros_for_missing_protocol.tl"
profile_rows "$STDLIB_TLCI_DIR/for-diagnostic-embedded.stdout" "$STDLIB_TLCI_DIR/for-diagnostic-embedded.stderr" \
    "$STDLIB_TLCI_DIR/for-diagnostic-embedded.text" <<'ROWS'
has is missing protocol function
ROWS
route_same for-diagnostic text

step "verify vector residual routing differential"
verify_residual_route vector-full-residual "$ROOT/tests/integration/compile_profile_vector_full.tl" \
    stdlib.vector/vector
verify_residual_route vector-core-residual "$ROOT/tests/integration/compile_profile_vector_core.tl" \
    stdlib.vector/vector
# The borrowed TextBuf family is the production consumer of unresolved
# lifetime-parameterized nominal type templates.
verify_residual_route text-buf-borrowed-lifetime-residual "$ROOT/tests/integration/stdlib_text_buf.tl" \
    stdlib.text_buf_borrowed/borrowed
# The module generator's malformed-capability diagnostic on both routes. Native
# callback diagnostics are anchored at the invocation; the interpreted route can
# keep a transformer-expression primary span, so the headlines must match and
# both must name the invocation.
route_reject vector-diagnostic "$ROOT/tests/safety/vector_invalid_capability_reject.tl"
for vector_route in embedded interpreted; do
    profile_rows "$STDLIB_TLCI_DIR/vector-diagnostic-$vector_route.stdout" \
        "$STDLIB_TLCI_DIR/vector-diagnostic-$vector_route.stderr" \
        "$STDLIB_TLCI_DIR/vector-diagnostic-$vector_route.text" <<'ROWS'
has vector: optional capability must be bare `core`
has in expansion of macro `stdlib.vector/vector` invoked here
ROWS
    head -n 1 "$STDLIB_TLCI_DIR/vector-diagnostic-$vector_route.text" \
        > "$STDLIB_TLCI_DIR/vector-diagnostic-$vector_route.headline"
done
route_same vector-diagnostic headline

step "verify json/serialize residual routing differential"
verify_residual_route serialize-json-residual "$ROOT/tests/integration/stdlib_serialize_json.tl" \
    stdlib.json/decode-int \
    stdlib.serialize/encode-value \
    stdlib.serialize/decode-value \
    stdlib.serialize/decode-field \
    stdlib.serialize/enum-source-import \
    stdlib.serialize/nested-import-for-type \
    stdlib.serialize/encode-tuple-elements \
    stdlib.serialize/decode-tuple-items \
    stdlib.serialize/encode-enum-payload-elements \
    stdlib.serialize/decode-enum-payload-items \
    stdlib.serialize/nested-imports-for-tuple \
    stdlib.serialize/nested-imports-for-enum-payloads

# Every operand-count arm of the public concatenator; the native result must
# match interpreted output and exit 42.
step "verify public str-cat arity routing differential"
route_pair str-cat-arities "$ROOT/tests/integration/str_cat_native_arities.tl"
route_rows str-cat-arities embedded <<'ROWS'
c typecheck.macro.stdlib_tlci_native_dispatches >= 1
c typecheck.macro.stdlib_tlci_load_failures = 0
ROWS
route_rows str-cat-arities interpreted <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
ROWS
route_native_exit str-cat-arities

# The scoped concatenator's fixed arities, by bytes and by behavior.
step "verify scoped str-cat routing differential"
route_pair scoped-cat "$ROOT/tests/integration/str_cat_scoped_region.tl"
route_rows scoped-cat embedded <<'ROWS'
c typecheck.macro.stdlib_tlci_native_dispatches >= 1
ROWS
route_rows scoped-cat interpreted <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
ROWS
route_native_exit scoped-cat

# The template node kinds the json/serialize/text_buf/math hooks use: `return`,
# `box`/`deref`, dotted `set!` places and float literals inside quasiquotes.
step "verify template node kind routing differential"
route_pair template-nodes "$ROOT/tests/integration/tlci_native_template_nodes.tl"
route_rows template-nodes embedded <<'ROWS'
c typecheck.macro.stdlib_tlci_native_dispatches >= 1
ROWS
route_rows template-nodes interpreted <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
ROWS

# The modified root reached by a non-`stdlib` path spelling, from a working
# directory without a `stdlib/` fallback, still typechecks the root's own
# modules against that root's core-macros prelude.
route_run pathroot "$STDLIB_TLCI_DIR" compile "$ROOT/tests/integration/array_qualified_macros.tl" \
    --stdlib-root modified-root/stdlib
[ "$route_status" -eq 0 ] || {
    show_failure_logs "$STDLIB_TLCI_DIR/pathroot.stdout" "$STDLIB_TLCI_DIR/pathroot.stderr"
    fail "path-spelled modified stdlib root failed to typecheck"
}
profile_rows "$STDLIB_TLCI_DIR/pathroot.stdout" "$STDLIB_TLCI_DIR/pathroot.stderr" <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
c typecheck.macro.stdlib_source_interpreted >= 1
ROWS
if ! cmp -s "$STDLIB_TLCI_EMBEDDED_ASM" "$STDLIB_TLCI_DIR/pathroot.s"; then
    diff -u "$STDLIB_TLCI_EMBEDDED_ASM" "$STDLIB_TLCI_DIR/pathroot.s" >&2 || true
    fail "path-spelled modified stdlib root changed generated assembly"
fi

# Index folds that stop early, repeat or reverse still compile and run; only a
# route differential catches them. Both folds must fire.
step "verify tlci index-fold route differential"
route_pair folds "$ROOT/tests/integration/tlci_native_index_folds.tl"
route_rows folds embedded <<'ROWS'
c typecheck.macro.stdlib_tlci_native_dispatches >= 1
c typecheck.macro.stdlib_tlci_catalog_misses = 0
has stdlib.str_cat_runtime/str-cat-pack arity=3
has stdlib.fs/path-join-fold arity=3
ROWS
route_rows folds interpreted <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
ROWS

# Computed string-dispatch scrutinees pick an arm inside the native entry, so a
# wrong probe result silently selects another expansion.
step "verify computed scrutinee routing differential"
route_pair scrutinee "$ROOT/tests/integration/tlci_native_computed_scrutinee.tl"
route_rows scrutinee embedded <<'ROWS'
c typecheck.macro.stdlib_tlci_native_dispatches >= 1
ROWS
route_rows scrutinee interpreted <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
ROWS

# Definition-site aliases retained only in a lazy surface summary must survive
# another import loading the shared dependency first (json-first is the
# failure ordering).
step "verify lazy macro definition import order"
while IFS=$TAB read -r import_order primary; do
    route_run "import-order-$import_order" "$STDLIB_TLCI_DIR" compile \
        "$ROOT/$primary"
    [ "$route_status" -eq 0 ] || {
        show_failure_logs "$STDLIB_TLCI_DIR/import-order-$import_order.stdout" \
            "$STDLIB_TLCI_DIR/import-order-$import_order.stderr"
        fail "lazy macro definition import-order fixture $import_order failed"
    }
done < "$WORKDIR/import-order.tsv"
if ! cmp -s "$STDLIB_TLCI_DIR/import-order-repro.s" "$STDLIB_TLCI_DIR/import-order-format_first.s"; then
    diff -u "$STDLIB_TLCI_DIR/import-order-format_first.s" "$STDLIB_TLCI_DIR/import-order-repro.s" >&2 || true
    fail "import order changed lazy macro definition-context assembly"
fi

# `stdlib.hash/hash` generates its module in the wildcard arm of a type-kind
# match; a wrong module name or dropped declaration still compiles and runs.
# It is a real source-lowered Module result.
step "verify tlci wildcard-arm route differential"
route_pair wildcard "$ROOT/tests/integration/tlci_native_wildcard_arms.tl"
route_rows wildcard embedded <<'ROWS'
c typecheck.macro.stdlib_tlci_native_dispatches >= 1
c typecheck.macro.stdlib_tlci_native_module_results >= 1
has stdlib.hash/hash arity=1
has stdlib.hash/inline-hash arity=3
has stdlib.eq/inline-eq arity=3
ROWS
route_rows wildcard interpreted <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
ROWS

# `stdlib.format/format` scans the template at comptime, then `format-expand`
# and `format-expand-call` bind the plan; an off-by-one still compiles and runs.
step "verify tlci format-scanner route differential"
route_pair format "$ROOT/tests/integration/tlci_native_format_scanner.tl"
route_rows format embedded <<'ROWS'
c typecheck.macro.stdlib_tlci_native_dispatches >= 1
has stdlib.format/format arity=
has stdlib.format/format-expand arity=
has stdlib.format/format-expand-call arity=
ROWS
route_rows format interpreted <<'ROWS'
c typecheck.macro.stdlib_tlci_catalog_hits = 0
ROWS

# The scanner's rejection paths are reported by the macro itself; compare the
# rendered diagnostics, not just the exit status.
step "verify tlci format-scanner diagnostic differential"
FMT_DIAG_DIR="$STDLIB_TLCI_DIR/format-diagnostics"
rm -rf "$FMT_DIAG_DIR"
mkdir -p "$FMT_DIAG_DIR"
cat > "$FMT_DIAG_DIR/unmatched-open.tl" <<'FIXTURE'
(import stdlib.format)
(import stdlib.io)
(define (main) : i64
  (begin (io.print-format "{}" (format.format "a{")) 0))
FIXTURE
cat > "$FMT_DIAG_DIR/too-few-arguments.tl" <<'FIXTURE'
(import stdlib.format)
(import stdlib.io)
(define one : i64 1)
(define (main) : i64
  (begin (io.print-format "{}" (format.format "{} {}" one)) 0))
FIXTURE
cat > "$FMT_DIAG_DIR/too-many-arguments.tl" <<'FIXTURE'
(import stdlib.format)
(import stdlib.io)
(define one : i64 1)
(define two : i64 2)
(define (main) : i64
  (begin (io.print-format "{}" (format.format "{}" one two)) 0))
FIXTURE
cat > "$FMT_DIAG_DIR/unmatched-close.tl" <<'FIXTURE'
(import stdlib.format)
(import stdlib.io)
(define (main) : i64
  (begin (io.print-format "{}" (format.format "a}b")) 0))
FIXTURE
cat > "$FMT_DIAG_DIR/non-literal-template.tl" <<'FIXTURE'
(import stdlib.format)
(import stdlib.io)
(define template : String "{}")
(define (main) : i64
  (begin (io.print-format "{}" (format.format template 1)) 0))
FIXTURE
for fmt_case in unmatched-open too-few-arguments too-many-arguments \
    unmatched-close non-literal-template; do
    route_reject "format-$fmt_case" "$FMT_DIAG_DIR/$fmt_case.tl"
    grep -q 'format: ' "$STDLIB_TLCI_DIR/format-$fmt_case-embedded.text" || {
        show_failure_logs "$STDLIB_TLCI_DIR/format-$fmt_case-embedded.stdout" \
            "$STDLIB_TLCI_DIR/format-$fmt_case-embedded.text"
        fail "embedded route reported no format diagnostic for $fmt_case"
    }
    route_same "format-$fmt_case" text
done

step "smoke check remaining compile-profile fixtures"
run_logged "$VECTOR_CORE_STDOUT" "$VECTOR_CORE_STDERR" "profiled compact vector fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_vector_core.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$VECTOR_FULL_STDOUT" "$VECTOR_FULL_STDERR" "profiled full vector fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_vector_full.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$VECTOR_ONE_STDOUT" "$VECTOR_ONE_STDERR" "profiled one-vector fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/compile_profile_vector_one_core.tl \
    -o "$VECTOR_ONE_ASM" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
    --stdlib-root . --stdlib-root stdlib --opt-level 1
run_logged "$VECTOR_FIVE_STDOUT" "$VECTOR_FIVE_STDERR" "profiled five-vector fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/compile_profile_vector_five_core.tl \
    -o "$VECTOR_FIVE_ASM" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
    --stdlib-root . --stdlib-root stdlib --opt-level 1
run_logged "$VECTOR_STRUCT_STDOUT" "$VECTOR_STRUCT_STDERR" "profiled struct-vector fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/compile_profile_vector_struct_full.tl \
    -o "$VECTOR_STRUCT_ASM" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
    --stdlib-root . --stdlib-root stdlib --opt-level 1
run_logged "$VECTOR_STRUCT_CHECK_STDOUT" "$VECTOR_STRUCT_CHECK_STDERR" "profiled struct-vector fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_vector_struct_full.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$GEN_IMPORT_STDOUT" "$GEN_IMPORT_STDERR" "profiled generated import fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_generated_import.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$CTFE_SPLICE_STDOUT" "$CTFE_SPLICE_STDERR" "profiled additive CTFE splice fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_ctfe_splice_delta.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$PENDING_LAYOUT_STDOUT" "$PENDING_LAYOUT_STDERR" "profiled waiting layout fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_pending_layouts.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$RESULT_IMPORT_STDOUT" "$RESULT_IMPORT_STDERR" "profiled generated result import fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_result_import.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$CROSS_SINGLE_STDOUT" "$CROSS_SINGLE_STDERR" "profiled cross-file single-compilation fixture check failed" \
    "$PROFILE_BIN" check \
    tests/integration/compile_profile_cross_file_single_compilation.tl --stdlib-root . \
    --stdlib-root stdlib
run_logged "$GEN_IMPORT_INERT_STDOUT" "$GEN_IMPORT_INERT_STDERR" "profiled inert generated import fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_generated_import_inert.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$REPLAY_STDOUT" "$REPLAY_STDERR" "profiled generated replay fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_generated_replay_lazy.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$LAYOUT_STDOUT" "$LAYOUT_STDERR" "profiled layout/spec fixture check failed" \
    "$PROFILE_BIN" check tests/integration/compile_profile_layout_spec.tl \
    --stdlib-root . --stdlib-root stdlib
run_logged "$OPT_STDOUT" "$OPT_STDERR" "profiled optimized fixture compile failed" \
    "$PROFILE_BIN" compile tests/integration/compile_profile_optimizer_escape.tl \
    -o "$OPT_ASM" --target "$NL_BOOTSTRAP_TARGET" $(native_target_cfg_args) \
    --stdlib-root . --stdlib-root stdlib --opt-level 1
profile_rows "$OPT_STDOUT" "$OPT_STDERR" <<'ROWS'
has compile-profile|total|
ROWS
}

run_identity_differential() {
    step "verify exhaustive stdlib tlci identity differential"
    run_tracked sh scripts/verify-stdlib-tlci-identity-differential.sh "$PROFILE_BIN"
}

# One main.tl compile runs at a time: the detail build, then the selfhost probe,
# which builds the compact-summary CLI with it alongside the fixture workers.
ACTIVE_LANES=
_active_count=0
wait_lane() {
    _wl_id=$1
    eval "_wl_pid=\$_pid_$_wl_id"
    _wl_rc=0
    wait "$_wl_pid" || _wl_rc=$?
    eval "_rc_$_wl_id=\$_wl_rc"
    _wl_next_lanes=
    _wl_next_pids=
    for _wl_other in $ACTIVE_LANES; do
        [ "$_wl_other" != "$_wl_id" ] || continue
        eval "_wl_opid=\$_pid_$_wl_other"
        _wl_next_lanes="${_wl_next_lanes:+$_wl_next_lanes }$_wl_other"
        _wl_next_pids="${_wl_next_pids:+$_wl_next_pids }$_wl_opid"
    done
    ACTIVE_LANES=$_wl_next_lanes
    ACTIVE_BG_PIDS=$_wl_next_pids
    _active_count=$((_active_count - 1))
}
start_lane() {
    [ "$_active_count" -lt "$COMPILE_PROFILE_WORKERS" ] || wait_lane "${ACTIVE_LANES%% *}"
    ( lane "$2" "$3" ) > "$WORKDIR/lane-$2.log" 2>&1 &
    eval "_pid_$1=\$!"
    ACTIVE_LANES="${ACTIVE_LANES:+$ACTIVE_LANES }$1"
    ACTIVE_BG_PIDS="${ACTIVE_BG_PIDS:+$ACTIVE_BG_PIDS }$!"
    _active_count=$((_active_count + 1))
}

start_lane profile_build profile-build run_profile_build
[ "$COMPILE_PROFILE_WORKERS" -eq 1 ] || start_lane compiler compiler run_compiler_lane
wait_lane profile_build
cat "$WORKDIR/lane-profile-build.log" || true
if [ "$_rc_profile_build" -ne 0 ]; then
    cleanup_bg_pids
    fail "profile-enabled CLI build lane failed (status $_rc_profile_build)"
fi

# ci-verify reuses this one profile compiler for the sustained production-route
# gate instead of paying for a second full self-compile. The handoff is written
# only after a successful link and consumed only after this verifier passes.
if [ -n "${TYPELISP_COMPILE_PROFILE_CLI_PATH_FILE:-}" ]; then
    mkdir -p "$(dirname -- "$TYPELISP_COMPILE_PROFILE_CLI_PATH_FILE")"
    printf '%s\n' "$PROFILE_BIN" > "$TYPELISP_COMPILE_PROFILE_CLI_PATH_FILE"
fi

[ "$COMPILE_PROFILE_WORKERS" -ne 1 ] || start_lane compiler compiler run_compiler_lane
start_lane surface surface run_surface_lane
start_lane fixtures_a fixtures-a run_profile_fixtures_a
start_lane fixtures_b fixtures-b run_profile_fixtures_b
start_lane comptime_host comptime-host run_comptime_host_smoke
start_lane identity identity run_identity_differential
for _wl_rem in $ACTIVE_LANES; do
    wait_lane "$_wl_rem"
done

cat "$WORKDIR/lane-fixtures-a.log" || true
cat "$WORKDIR/lane-surface.log" || true
cat "$WORKDIR/lane-compiler.log" || true
cat "$WORKDIR/lane-fixtures-b.log" || true
cat "$WORKDIR/lane-comptime-host.log" || true
cat "$WORKDIR/lane-identity.log" || true

[ "$_rc_fixtures_a" -eq 0 ] || fail "compile-profile fixtures-a lane failed (status $_rc_fixtures_a)"
[ "$_rc_surface" -eq 0 ] || fail "compile-profile surface/selfhost lane failed (status $_rc_surface)"
[ "$_rc_compiler" -eq 0 ] || fail "compile-profile compiler lane failed (status $_rc_compiler)"
[ "$_rc_fixtures_b" -eq 0 ] || fail "compile-profile fixtures-b lane failed (status $_rc_fixtures_b)"
[ "$_rc_comptime_host" -eq 0 ] || fail "compile-profile comptime-host lane failed (status $_rc_comptime_host)"
[ "$_rc_identity" -eq 0 ] || fail "compile-profile identity-differential lane failed (status $_rc_identity)"

cmp "$SURFACE_SOURCE_ASM" "$WORKDIR/surface-source-mismatch.s" >/dev/null ||
    fail "source-mismatch fallback differs from explicit source output"
cmp "$SURFACE_SOURCE_ASM" "$WORKDIR/surface-producer-mismatch.s" >/dev/null ||
    fail "producer-mismatch fallback differs from explicit source output"
cmp "$BATCH_ARITH" "$NORMAL_BATCH_ARITH" >/dev/null ||
    fail "profile-enabled batch changed normal arithmetic assembly"
cmp "$BATCH_FUNCTIONS" "$NORMAL_BATCH_FUNCTIONS" >/dev/null ||
    fail "profile-enabled batch changed normal functions assembly"

echo "[compile-profile] ok"
