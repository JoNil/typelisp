#!/usr/bin/env sh
set -eu

# measure-instruction-counts.sh - local Linux instruction counts.
#
# This is a repeatable measurement harness, not a CI gate. It records executed
# instructions of the full process: the Cachegrind `Ir` event for TypeLisp
# benchmark binaries, and the pinned Intel SDE's `-icount` for a compiler
# self-compile command. Each benchmark's baseline.c is also built with stock
# `clang -O2` and run natively, uncounted: its stdout, stderr and exit status
# must equal the TypeLisp program's. TypeLisp benchmark rows reproduce
# across supported WSL/Linux and CI hosts. The full-process self_compile
# absolute count is environment-specific; compare two trees back to back on one
# host and use their delta.
#
# The self_compile metric measures an opt2-built stage2 compiling src/main.tl,
# matching the linux-self-compile-measurement CI gate (scripts/self-compile.sh,
# self_compile/compile_cli_opt1). When no compiler is given explicitly, the
# harness builds that stage2 from the seed (seed -> stage1 -> stage2, opt2) so a
# standalone run measures the same register-allocated compiler CI does rather
# than the older seed. Pass a compiler explicitly (positional arg or
# TYPELISP_BIN) to measure it as-is, or set TYPELISP_IR_SELF_STAGE2=0 to measure
# the raw seed.
#
# SDE executes the compiler natively under one emulated chip, so its CPUID does
# not depend on the host; every x86-64-v3 host runs that chip without emulating
# instructions. Address-space randomization is off: the compiler's count varies
# by a few instructions with its address layout. scripts/fetch-sde.sh pins the
# release and verifies its hash before every measurement.
#
# Cachegrind runs with VEX guest chasing disabled (--vex-guest-chase=no). With
# chasing on, VEX extends a superblock through unconditional jumps and the Ir
# attributed to a block is charged even when a conditional exit inside the
# chased superblock is taken, so the count includes instructions that never
# executed; the size of the error depends on branch layout (callgrind and
# exp-bbv agree with the chase-free figures).
# Without chasing every superblock ends at a branch and Ir is the number of
# instructions the process actually retired, which is what this metric is for.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

RUNS=${TYPELISP_IR_RUNS:-3}
JOBS=${TYPELISP_IR_JOBS:-1}
COMPILER_CACHE_MISSES=0
FILTER=${TYPELISP_IR_FILTER:-}
CASES=${TYPELISP_IR_CASES:-}
CASES_SET=0
if [ "${TYPELISP_IR_CASES+x}" = x ]; then
    CASES_SET=1
fi
WORKDIR=${TYPELISP_IR_OUT:-target/instruction-counts}
OPT_LEVEL=${TYPELISP_IR_OPT_LEVEL:-1}
# Benchmark binaries are built at opt-level 2 so the TypeLisp/C comparison is
# release-vs-release (clang -O2). This is independent of OPT_LEVEL, which only
# selects the self-compile throughput metric's optimizer level.
BENCH_OPT_LEVEL=${TYPELISP_IR_BENCH_OPT_LEVEL:-2}
MEASURE_BENCHMARKS=1
MEASURE_SELF_COMPILE=1
SELF_TEST=0
SDE_CHIP=-hsw

usage() {
    cat <<'EOF'
usage: scripts/measure-instruction-counts.sh [options] [typelisp-seed]

Options:
  --runs N              Repeated counted runs per case (default: 3)
  --jobs N              Parallel benchmark worker count (default: 1)
  --compiler-cache-misses
                        Measure cache misses of the self_compile compiler
                        invocation only (opt-in)
  --filter TEXT         Run benchmark names containing TEXT
  --cases LIST          Run exact comma-separated benchmark names
  --output DIR          Output root (default: target/instruction-counts)
  --opt-level N         Self-compile opt level 0, 1, or 2 (default: 1)
                        (benchmark binaries always build at opt-level 2)
  --benchmarks-only     Measure benchmark binaries only
  --self-compile-only   Measure compiler self-compile only
  --skip-benchmarks     Do not measure benchmark binaries
  --skip-self-compile   Do not measure compiler self-compile
  --self-test           Verify output parity, selectors, the self_compile
                        overlay and the SDE count parser with stub tools; does
                        not require a TypeLisp compiler
  -h, --help            Show this help

Environment:
  TYPELISP_BIN          Seed compiler when no argument is given
  TYPELISP_IR_RUNS      Default --runs
  TYPELISP_IR_FILTER    Default --filter
  TYPELISP_IR_CASES     Default --cases
  TYPELISP_IR_OUT       Default --output
  TYPELISP_IR_OPT_LEVEL Default --opt-level (self-compile only)
  TYPELISP_IR_BENCH_OPT_LEVEL
                        Benchmark binary opt level (default: 2)
  TYPELISP_SDE_CACHE    Intel SDE archive directory (default: target/sde)
EOF
}

SEED_ARG=
while [ "$#" -gt 0 ]; do
    case "$1" in
        --runs)
            [ "$#" -ge 2 ] || {
                echo "missing value for --runs" >&2
                exit 2
            }
            RUNS=$2
            shift 2
            ;;
        --jobs)
            [ "$#" -ge 2 ] || {
                echo "missing value for --jobs" >&2
                exit 2
            }
            JOBS=$2
            shift 2
            ;;
        --compiler-cache-misses)
            COMPILER_CACHE_MISSES=1
            shift
            ;;
        --filter)
            [ "$#" -ge 2 ] || {
                echo "missing value for --filter" >&2
                exit 2
            }
            FILTER=$2
            shift 2
            ;;
        --cases)
            [ "$#" -ge 2 ] || {
                echo "missing value for --cases" >&2
                exit 2
            }
            CASES=$2
            CASES_SET=1
            shift 2
            ;;
        --output)
            [ "$#" -ge 2 ] || {
                echo "missing value for --output" >&2
                exit 2
            }
            WORKDIR=$2
            shift 2
            ;;
        --opt-level)
            [ "$#" -ge 2 ] || {
                echo "missing value for --opt-level" >&2
                exit 2
            }
            OPT_LEVEL=$2
            shift 2
            ;;
        --benchmarks-only)
            MEASURE_BENCHMARKS=1
            MEASURE_SELF_COMPILE=0
            shift
            ;;
        --self-compile-only)
            MEASURE_BENCHMARKS=0
            MEASURE_SELF_COMPILE=1
            shift
            ;;
        --skip-benchmarks)
            MEASURE_BENCHMARKS=0
            shift
            ;;
        --skip-self-compile)
            MEASURE_SELF_COMPILE=0
            shift
            ;;
        --self-test)
            SELF_TEST=1
            shift
            ;;
        -h | --help)
            usage
            exit 0
            ;;
        -*)
            echo "unknown option: $1" >&2
            usage >&2
            exit 2
            ;;
        *)
            if [ -n "$SEED_ARG" ]; then
                echo "only one typelisp seed may be provided" >&2
                exit 2
            fi
            SEED_ARG=$1
            shift
            ;;
    esac
done

case "$RUNS" in
    "" | *[!0-9]* | 0)
        echo "--runs must be a positive integer: $RUNS" >&2
        exit 2
        ;;
esac

GATE_FAIL_PREFIX='[ir-count] '
. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-benchmark.sh"

if [ "$CASES_SET" -eq 1 ]; then
    _ir_allowed_cases=$(benchmark_discover_cases "$ROOT") || exit 1
    benchmark_selector_validate --cases "$CASES" "$_ir_allowed_cases" || exit 2
    _ir_cases_rest=$CASES
    while :; do
        case "$_ir_cases_rest" in
            *,*)
                _ir_case=${_ir_cases_rest%%,*}
                _ir_cases_rest=${_ir_cases_rest#*,}
                _ir_more=1
                ;;
            *)
                _ir_case=$_ir_cases_rest
                _ir_more=0
                ;;
        esac
        [ -f "$ROOT/benchmarks/$_ir_case/baseline.c" ] ||
            fail "selected benchmark $_ir_case has bench.tl but no baseline.c"
        if [ -n "$FILTER" ]; then
            case "$_ir_case" in
                *"$FILTER"*) ;;
                *) fail "exact benchmark case $_ir_case is excluded by --filter: $FILTER" ;;
            esac
        fi
        [ "$_ir_more" -eq 1 ] || break
    done
fi

case "$JOBS" in
    "" | *[!0-9]* | 0)
        echo "--jobs must be a positive integer: $JOBS" >&2
        exit 2
        ;;
esac

case "$OPT_LEVEL" in
    0 | 1 | 2) ;;
    *)
        echo "--opt-level must be 0, 1, or 2: $OPT_LEVEL" >&2
        exit 2
        ;;
esac

if [ "$SELF_TEST" -eq 0 ] && [ "$MEASURE_BENCHMARKS" -eq 0 ] && [ "$MEASURE_SELF_COMPILE" -eq 0 ]; then
    echo "nothing to measure: both benchmark and self-compile modes are disabled" >&2
    exit 2
fi

if [ "$COMPILER_CACHE_MISSES" -eq 1 ] && [ "$MEASURE_SELF_COMPILE" -eq 0 ]; then
    echo "--compiler-cache-misses requires self-compile measurement" >&2
    exit 2
fi

if [ "$COMPILER_CACHE_MISSES" -eq 1 ]; then
    . "$ROOT/scripts/lib-benchmark-cycles.sh"
fi

case "$(uname -s)" in
    Linux*) ;;
    *)
        echo "instruction-count harness is Linux-only"
        exit 0
        ;;
esac

. "$ROOT/scripts/lib-native-link.sh"
native_link_detect_host
configure_toolchain

tools="awk tr sed basename dirname cmp realpath"
# self_compile fallbacks overlay only the SC_PROCEDURE_FILES onto an older
# checkout, so its measurement must not need the benchmark tools. The self-test
# stubs them.
if [ "$SELF_TEST" -eq 0 ]; then
    if [ "$MEASURE_BENCHMARKS" -eq 1 ]; then tools="valgrind clang $tools"; fi
    if [ "$COMPILER_CACHE_MISSES" -eq 1 ]; then tools="valgrind $tools"; fi
fi
if [ "$MEASURE_SELF_COMPILE" -eq 1 ]; then tools="setarch $tools"; fi
for tool in $tools; do
    command -v "$tool" >/dev/null 2>&1 || {
        echo "missing tool: $tool" >&2
        exit 1
    }
done
VALGRIND=$(command -v valgrind || true)

# SELF_STAGE2 (default on) builds an opt2 stage2 from the seed so a standalone
# run measures the same register-allocated self-hosted compiler as the CI
# instruction-count gate (check-instruction-counts.sh passes its bootstrap
# stage2 in explicitly). An explicit compiler -- a positional seed (CI passes
# its prebuilt stage2 here) or TYPELISP_BIN -- is measured as given. Set
# TYPELISP_IR_SELF_STAGE2=0 to measure the raw seed instead (faster, but does
# not reflect the metric CI ratchets).
SELF_STAGE2=${TYPELISP_IR_SELF_STAGE2:-1}
BUILD_STAGE2_FROM_SEED=0
if [ "$SELF_TEST" -eq 1 ]; then
    [ -z "$SEED_ARG" ] || fail "--self-test does not accept a TypeLisp compiler"
    COMPILER=/bin/true
else
    bench_compiler "$SEED_ARG"
    if [ -z "$SEED_ARG" ] && [ -z "${TYPELISP_BIN:-}" ] && [ "$SELF_STAGE2" = 1 ]; then
        BUILD_STAGE2_FROM_SEED=1
    fi
fi

if [ "$SELF_TEST" -eq 0 ] &&
    [ "$MEASURE_SELF_COMPILE" -eq 1 ] &&
    [ "${GITHUB_ACTIONS:-}" != true ]; then
    echo "[ir-count] note: local self_compile absolute counts are environment-specific" >&2
    echo "[ir-count] measure base and branch back to back on this host and compare their delta" >&2
    echo "[ir-count] the checked absolute baseline is owned by Linux CI; see perf/README.md" >&2
fi

case "$(realpath -m -- "$WORKDIR")" in
    "$(realpath -m -- "$ROOT")/target/"*) ;;
    *) fail "--output must be inside this checkout's target/ scratch root: $WORKDIR" ;;
esac
rm -rf -- "${WORKDIR:?}"
mkdir -p "$WORKDIR/bin" "$WORKDIR/logs"

if [ "$BUILD_STAGE2_FROM_SEED" -eq 1 ]; then
    echo "[ir-count] building opt2 stage2 from seed to match the CI self-compile metric" >&2
    echo "[ir-count]   (set TYPELISP_IR_SELF_STAGE2=0 to measure the raw seed instead)" >&2
    build_selfhost_stage2 "$ROOT" "$COMPILER" "$WORKDIR/stage2-compiler" || exit 1
    COMPILER=$(selfhost_stage2_path "$WORKDIR/stage2-compiler")
    [ -x "$COMPILER" ] || {
        echo "stage2 compiler not executable after build: $COMPILER" >&2
        exit 1
    }
fi
RUNS_TSV="$WORKDIR/runs.tsv"
SUMMARY_TSV="$WORKDIR/summary.tsv"
printf 'kind\tname\trun\tir_count\texit_status\n' > "$RUNS_TSV"
printf 'kind\tname\tir_count\tmin_ir\tmax_ir\truns\tstable\n' > "$SUMMARY_TSV"
if [ "$COMPILER_CACHE_MISSES" -eq 1 ]; then
    bench_compiler_cache_init "$WORKDIR" "$COMPILER"
fi

observable_outputs_match() {
    _oom_left_status=$1
    _oom_left_stdout=$2
    _oom_left_stderr=$3
    _oom_right_status=$4
    _oom_right_stdout=$5
    _oom_right_stderr=$6

    [ "$_oom_left_status" = "$_oom_right_status" ] &&
        cmp -s "$_oom_left_stdout" "$_oom_right_stdout" &&
        cmp -s "$_oom_left_stderr" "$_oom_right_stderr"
}

assert_observable_outputs_match() {
    _aoom_label=$1
    shift
    if observable_outputs_match "$@"; then
        return 0
    fi

    echo "[ir-count] observable output differs: $_aoom_label" >&2
    echo "[ir-count] left:  status=$1 stdout=$2 stderr=$3" >&2
    echo "[ir-count] right: status=$4 stdout=$5 stderr=$6" >&2
    if command -v diff >/dev/null 2>&1; then
        diff -u "$2" "$5" >&2 || true
        diff -u "$3" "$6" >&2 || true
    fi
    exit 1
}

run_cachegrind() {
    kind=$1
    name=$2
    run=$3
    shift 3
    safe="$WORKDIR/logs/$(bench_safe_name "$kind-$name-$run")"
    bench_cachegrind "$kind/$name run $run" "$safe.cachegrind.out" "$safe.stdout" "$safe.stderr" \
        env -i LC_ALL=C "$VALGRIND" \
        --quiet --tool=cachegrind \
        --vex-guest-chase=no \
        --cachegrind-out-file="$safe.cachegrind.out" \
        "$@"
    printf '%s\t%s\t%s\t%s\t%s\n' "$kind" "$name" "$run" "$BENCH_IR" "$BENCH_STATUS" >> "$RUNS_TSV"
}

# sde_icount_read FILE  ->  the count of a complete, single-threaded SDE count
# file: exactly thread 0's line and the end marker.
sde_icount_read() {
    awk '
        NR == 1 && /^\$\$ TID: 0 ICOUNT: [1-9][0-9]*$/ { count = $5; next }
        NR == 2 && $0 == "# $eof" { complete = 1; next }
        { exit 1 }
        END { if (NR != 2 || !complete || count == "") exit 1; print count }
    ' "$1"
}

run_sde_icount() {
    kind=$1
    name=$2
    run=$3
    shift 3
    safe="$WORKDIR/logs/$(bench_safe_name "$kind-$name-$run")"
    set +e
    setarch -R env -i LC_ALL=C "$SDE" "$SDE_CHIP" \
        -icount -icount_stderr 0 -icount_file "$safe.icount" \
        -- "$@" >"$safe.stdout" 2>"$safe.stderr"
    BENCH_STATUS=$?
    set -e
    BENCH_IR=$(sde_icount_read "$safe.icount") || {
        bench_show_logs "$safe.stdout" "$safe.stderr"
        fail "SDE wrote no complete single-thread count for $kind/$name run $run (exit $BENCH_STATUS)"
    }
    { printf 'cmd: %s\n' "$*"; cat "$safe.icount"; } > "$safe.icount.out"
    printf '%s\t%s\t%s\t%s\t%s\n' "$kind" "$name" "$run" "$BENCH_IR" "$BENCH_STATUS" >> "$RUNS_TSV"
}

# measure_repeated KIND NAME REQUIRE_ZERO COUNTER COMMAND...
#   COUNTER is `run_cachegrind` or `run_sde_icount`.
measure_repeated() {
    kind=$1
    name=$2
    require_zero=$3
    counter=$4
    shift 4

    first=
    min=
    max=
    first_status=
    first_stdout=
    first_stderr=
    status_stable=1
    run=1
    while [ "$run" -le "$RUNS" ]; do
        echo "[ir-count] $kind/$name run $run"
        "$counter" "$kind" "$name" "$run" "$@"
        current_stdout="$safe.stdout"
        current_stderr="$safe.stderr"
        if [ "$require_zero" -eq 1 ] && [ "$BENCH_STATUS" -ne 0 ]; then
            bench_show_logs "$current_stdout" "$current_stderr"
            fail "$kind/$name run $run exited $BENCH_STATUS"
        fi
        if [ -z "$first" ]; then
            first=$BENCH_IR
            min=$BENCH_IR
            max=$BENCH_IR
            first_status=$BENCH_STATUS
            first_stdout=$current_stdout
            first_stderr=$current_stderr
        else
            assert_observable_outputs_match \
                "$kind/$name run 1 vs run $run" \
                "$first_status" "$first_stdout" "$first_stderr" \
                "$BENCH_STATUS" "$current_stdout" "$current_stderr"
            if [ "$BENCH_IR" -lt "$min" ]; then min=$BENCH_IR; fi
            if [ "$BENCH_IR" -gt "$max" ]; then max=$BENCH_IR; fi
            if [ "$BENCH_STATUS" != "$first_status" ]; then status_stable=0; fi
        fi
        run=$((run + 1))
    done

    stable=0
    if [ "$min" = "$max" ]; then
        stable=1
    fi
    printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\n' "$kind" "$name" "$first" "$min" "$max" "$RUNS" "$stable" >> "$SUMMARY_TSV"
    if [ "$stable" -ne 1 ]; then
        fail "$kind/$name Ir was not stable across $RUNS runs: min=$min max=$max"
    fi
    if [ "$status_stable" -ne 1 ]; then
        fail "$kind/$name exit status was not stable across $RUNS runs"
    fi
    LAST_SUMMARY_STATUS=$first_status
    LAST_SUMMARY_STDOUT=$first_stdout
    LAST_SUMMARY_STDERR=$first_stderr
}

# measure_benchmark BENCH_TL NAME: count the TypeLisp program, then require the
# same output from its baseline.c, built with stock `clang -O2` and run natively
# in the environment and with the arguments of the counted run.
measure_benchmark() {
    bench_tl=$1
    name=$2
    dir=$(dirname "$bench_tl")
    out="$WORKDIR/bin/$name"
    logs="$WORKDIR/logs/$(bench_safe_name "benchmark-$name")"
    bench_metadata "$dir/optimization.tsv"

    echo "[ir-count] build benchmark/typelisp $name"
    bench_build "$out.typelisp" "$logs.typelisp.build.stdout" "$logs.typelisp.build.stderr" \
        "failed to build benchmark $name" \
        "$COMPILER" build "$bench_tl" -o "$out.typelisp" \
        --target "$NL_BOOTSTRAP_TARGET" \
        --opt-level "$BENCH_OPT_LEVEL" \
        --stdlib-root stdlib \
        --stdlib-root src
    # shellcheck disable=SC2086
    measure_repeated benchmark/typelisp "$name" 0 run_cachegrind "$out.typelisp" $BENCH_ARGS

    bench_build "$out.c" "$logs.c.build.stdout" "$logs.c.build.stderr" \
        "failed to build C benchmark $name" \
        clang -O2 "$dir/baseline.c" -o "$out.c"
    c_status=0
    # shellcheck disable=SC2086
    env -i LC_ALL=C "$out.c" $BENCH_ARGS >"$logs.c.stdout" 2>"$logs.c.stderr" || c_status=$?
    assert_observable_outputs_match \
        "benchmark $name TypeLisp vs C" \
        "$LAST_SUMMARY_STATUS" "$LAST_SUMMARY_STDOUT" "$LAST_SUMMARY_STDERR" \
        "$c_status" "$logs.c.stdout" "$logs.c.stderr"
    echo "[ir-count] benchmark $name observable output matches across TypeLisp and C"
}

benchmark_selected() {
    name=$1
    if [ -n "$CASES" ]; then
        case ",$CASES," in
            *,"$name",*) ;;
            *) return 1 ;;
        esac
    fi
    if [ -n "$FILTER" ]; then
        case "$name" in
            *"$FILTER"*) ;;
            *) return 1 ;;
        esac
    fi
    return 0
}

measure_benchmarks() {
    matched=0
    explicit_selection=0
    if [ "$CASES_SET" -eq 1 ]; then
        explicit_selection=1
    fi
    _mb_order="$WORKDIR/cases.order"
    : > "$_mb_order"
    _mb_bench_tls=$(benchmark_discover_bench_tl "$ROOT") || exit 1
    while IFS= read -r bench_tl; do
        [ -n "$bench_tl" ] || continue
        dir=$(dirname "$bench_tl")
        name=$(basename "$dir")
        benchmark_selected "$name" || continue
        if [ ! -f "$dir/baseline.c" ]; then
            if [ "$explicit_selection" -eq 1 ]; then
                fail "selected benchmark $name has bench.tl but no baseline.c"
            fi
            echo "[ir-count] skip benchmark $name without baseline.c"
            continue
        fi
        matched=$((matched + 1))
        printf '%s\t%s\n' "$bench_tl" "$name" >> "$_mb_order"
    done <<EOF
$_mb_bench_tls
EOF
    [ "$matched" -gt 0 ] || fail "no benchmark cases matched filter='$FILTER' cases='$CASES'"

    if [ "$JOBS" -le 1 ] || [ "$matched" -le 1 ]; then
        while IFS="$(printf '\t')" read -r bench_tl name; do
            measure_benchmark "$bench_tl" "$name"
        done < "$_mb_order"
        return 0
    fi

    _mb_cases_dir="$WORKDIR/cases"
    mkdir -p "$_mb_cases_dir"
    _mb_fifo="$_mb_cases_dir/.slots"
    rm -f "$_mb_fifo"
    mkfifo "$_mb_fifo"
    exec 3<>"$_mb_fifo"
    _mb_s=0
    while [ "$_mb_s" -lt "$JOBS" ]; do
        printf 'slot\n' >&3
        _mb_s=$((_mb_s + 1))
    done

    _mb_pids=
    while IFS="$(printf '\t')" read -r bench_tl name; do
        IFS= read -r _mb_tok <&3
        _mb_cdir="$_mb_cases_dir/$name"
        mkdir -p "$_mb_cdir"
        (
            trap 'printf "slot\n" >&3' EXIT
            : > "$_mb_cdir/runs.tsv"
            : > "$_mb_cdir/summary.tsv"
            RUNS_TSV="$_mb_cdir/runs.tsv"
            SUMMARY_TSV="$_mb_cdir/summary.tsv"
            measure_benchmark "$bench_tl" "$name" > "$_mb_cdir/worker.log" 2>&1
        ) &
        _mb_pids="$_mb_pids $!"
    done < "$_mb_order"

    _mb_failed=0
    for _mb_pid in $_mb_pids; do
        if ! wait "$_mb_pid"; then
            _mb_failed=1
        fi
    done
    exec 3>&-
    rm -f "$_mb_fifo"

    while IFS="$(printf '\t')" read -r _bench_tl name; do
        _mb_cdir="$_mb_cases_dir/$name"
        if [ -f "$_mb_cdir/worker.log" ]; then
            cat "$_mb_cdir/worker.log"
        fi
    done < "$_mb_order"
    if [ "$_mb_failed" -ne 0 ]; then
        fail "one or more parallel benchmark measurements failed"
    fi

    while IFS="$(printf '\t')" read -r _bench_tl name; do
        _mb_cdir="$_mb_cases_dir/$name"
        cat "$_mb_cdir/runs.tsv" >> "$RUNS_TSV"
        cat "$_mb_cdir/summary.tsv" >> "$SUMMARY_TSV"
    done < "$_mb_order"
}

run_observable_output_self_test() {
    observable_dir="$WORKDIR/observable-output-self-test"
    mkdir -p "$observable_dir"
    printf 'same output\n' > "$observable_dir/left.stdout"
    printf 'same output\n' > "$observable_dir/right.stdout"
    : > "$observable_dir/left.stderr"
    : > "$observable_dir/right.stderr"

    observable_outputs_match \
        0 "$observable_dir/left.stdout" "$observable_dir/left.stderr" \
        0 "$observable_dir/right.stdout" "$observable_dir/right.stderr" ||
        fail "observable-output self-test rejected identical results"

    printf 'different output\n' > "$observable_dir/right.stdout"
    if observable_outputs_match \
        0 "$observable_dir/left.stdout" "$observable_dir/left.stderr" \
        0 "$observable_dir/right.stdout" "$observable_dir/right.stderr"; then
        fail "observable-output self-test accepted different stdout"
    fi
    printf 'same output\n' > "$observable_dir/right.stdout"
    if observable_outputs_match \
        0 "$observable_dir/left.stdout" "$observable_dir/left.stderr" \
        1 "$observable_dir/right.stdout" "$observable_dir/right.stderr"; then
        fail "observable-output self-test accepted different exit status"
    fi
    printf 'unexpected diagnostic\n' > "$observable_dir/right.stderr"
    if observable_outputs_match \
        0 "$observable_dir/left.stdout" "$observable_dir/left.stderr" \
        0 "$observable_dir/right.stdout" "$observable_dir/right.stderr"; then
        fail "observable-output self-test accepted different stderr"
    fi
    echo "[ir-count] observable-output self-test passed"
}

run_self_compile_overlay_self_test() {
    # Model the older checkout used by self-compile.sh fallback: its ordinary
    # helpers exist, but the benchmark tools do not. Reaching the compiler check
    # proves that the overlaid procedure can initialize.
    _sco_root="$ROOT/$WORKDIR/self-compile-overlay"
    case "$WORKDIR" in /*) _sco_root="$WORKDIR/self-compile-overlay" ;; esac
    mkdir -p "$_sco_root/scripts" "$_sco_root/bin"
    for _sco_file in measure-instruction-counts.sh lib-benchmark.sh lib-gate.sh lib-native-link.sh lib-linux-entry.sh; do
        cp "$ROOT/scripts/$_sco_file" "$_sco_root/scripts/$_sco_file"
    done
    for _sco_tool in setarch awk tr sed basename dirname cmp realpath uname as ld; do
        ln -s "$(command -v "$_sco_tool")" "$_sco_root/bin/$_sco_tool"
    done
    if PATH="$_sco_root/bin" /bin/sh "$_sco_root/scripts/measure-instruction-counts.sh" \
        --self-compile-only "$_sco_root/no-compiler" > "$_sco_root/probe.log" 2>&1; then
        fail "self_compile overlay self-test unexpectedly accepted a missing compiler"
    fi
    if ! grep -F 'typelisp compiler is not executable:' "$_sco_root/probe.log" >/dev/null; then
        cat "$_sco_root/probe.log" >&2
        fail "self_compile overlay self-test did not reach the compiler check"
    fi
    echo "[ir-count] self_compile overlay self-test passed without the benchmark tools"

    # The same checkout with a stub compiler and SDE: only a zero exit, an
    # assembly file and one complete single-thread count make a measurement.
    printf '#!/bin/sh\necho "$0.sde"\n' > "$_sco_root/scripts/fetch-sde.sh"
    cat > "$_sco_root/scripts/fetch-sde.sh.sde" <<'EOF'
#!/bin/sh
while [ "$1" != -- ]; do
    [ "$1" != -icount_file ] || out=$2
    shift
done
shift
"$@"
status=$?
[ ! -f "$0.count" ] || cp "$0.count" "$out"
exit "$status"
EOF
    cat > "$_sco_root/compiler" <<'EOF'
#!/bin/sh
[ ! -f "$0.exit" ] || exit 3
[ -f "$0.silent" ] || echo asm > "$4"
EOF
    chmod +x "$_sco_root/scripts/fetch-sde.sh.sde" "$_sco_root/compiler"
    _sco_eof='# $eof'
    sde_count_case ok 'measured' "\$\$ TID: 0 ICOUNT: 1234" "$_sco_eof"
    grep -Fx "$(printf 'self_compile\tcompile_cli_opt1\t1234\t1234\t1234\t1\t1')" "$_sco_root/target/sde/summary.tsv" >/dev/null &&
        grep -F "cmd: $_sco_root/compiler compile src/main.tl -o " \
            "$_sco_root/target/sde/logs/self_compile-compile_cli_opt1-1.icount.out" >/dev/null ||
        fail "SDE count self-test did not record the count and its command"
    _sco_bad='SDE wrote no complete single-thread count'
    sde_count_case missing "$_sco_bad"
    sde_count_case empty "$_sco_bad" ''
    sde_count_case partial "$_sco_bad" "\$\$ TID: 0 ICOUNT: 1234"
    sde_count_case no-number "$_sco_bad" "\$\$ TID: 0 ICOUNT: " "$_sco_eof"
    sde_count_case corrupt "$_sco_bad" "\$\$ TID: 0 ICOUNT: 12x4" "$_sco_eof"
    sde_count_case zero "$_sco_bad" "\$\$ TID: 0 ICOUNT: 0" "$_sco_eof"
    sde_count_case no-count "$_sco_bad" "$_sco_eof"
    sde_count_case threads "$_sco_bad" "\$\$ TID: 1 ICOUNT: 5" "\$\$ TID: 0 ICOUNT: 1234" "$_sco_eof"
    sde_count_case trailing "$_sco_bad" "\$\$ TID: 0 ICOUNT: 1234" "$_sco_eof" "\$\$ TID: 1 ICOUNT: 5"
    : > "$_sco_root/compiler.silent"
    sde_count_case no-assembly 'self-compile did not write assembly' "\$\$ TID: 0 ICOUNT: 1234" "$_sco_eof"
    : > "$_sco_root/compiler.exit"
    sde_count_case compiler-exit 'run 1 exited 3' "\$\$ TID: 0 ICOUNT: 1234" "$_sco_eof"
    echo "[ir-count] SDE count self-test passed"
}

# sde_count_case NAME EXPECTED [COUNT_FILE_LINE...]
#   Measure the stubs with that count file. EXPECTED is `measured`, or the
#   failure the harness must report.
sde_count_case() {
    _scc_name=$1
    _scc_want=$2
    shift 2
    rm -f "$_sco_root/scripts/fetch-sde.sh.sde.count"
    [ "$#" -eq 0 ] || printf '%s\n' "$@" > "$_sco_root/scripts/fetch-sde.sh.sde.count"
    _scc_got=measured
    env -u TYPELISP_IR_OUT -u TYPELISP_IR_OPT_LEVEL /bin/sh "$_sco_root/scripts/measure-instruction-counts.sh" \
        --self-compile-only --runs 1 --output target/sde "$_sco_root/compiler" \
        > "$_sco_root/$_scc_name.log" 2>&1 || _scc_got=failed
    case "$_scc_want:$_scc_got" in
        measured:measured) return 0 ;;
        measured:* | *:measured) ;;
        *) ! grep -F "$_scc_want" "$_sco_root/$_scc_name.log" >/dev/null || return 0 ;;
    esac
    cat "$_sco_root/$_scc_name.log" >&2
    fail "SDE count self-test $_scc_name: expected '$_scc_want', got $_scc_got"
}

run_selector_validation_self_test() {
    _srv_root="$ROOT/$WORKDIR/selector-fixture"
    case "$WORKDIR" in /*) _srv_root="$WORKDIR/selector-fixture" ;; esac
    rm -rf -- "$_srv_root"
    mkdir -p "$_srv_root/scripts" "$_srv_root/bin" "$_srv_root/benchmarks"
    for _srv_script_name in measure-instruction-counts.sh lib-gate.sh \
        lib-benchmark.sh lib-native-link.sh lib-linux-entry.sh; do
        cp "$ROOT/scripts/$_srv_script_name" "$_srv_root/scripts/$_srv_script_name"
    done
    for _srv_case in x x_extra y foo.bar; do
        mkdir -p "$_srv_root/benchmarks/$_srv_case"
        printf 'fn main() {}\n' > "$_srv_root/benchmarks/$_srv_case/bench.tl"
        printf 'int main(void) { return 0; }\n' > "$_srv_root/benchmarks/$_srv_case/baseline.c"
    done
    mkdir -p "$_srv_root/benchmarks/x_nobase"
    printf 'fn main() {}\n' > "$_srv_root/benchmarks/x_nobase/bench.tl"

    # Both build stubs write STUB_TL_BODY or STUB_C_BODY as the program.
    cat > "$_srv_root/bin/compiler" <<'EOF'
#!/bin/sh
printf '%s\n' "$*" >> "${STUB_COMPILER_LOG:?}"
out=
while [ "$#" -gt 0 ]; do
    if [ "$1" = "-o" ] && [ "$#" -ge 2 ]; then out=$2; shift 2; else shift; fi
done
[ -n "$out" ] || exit 1
printf '#!/bin/sh\n%s\n' "${STUB_TL_BODY:-echo ok}" > "$out"
chmod +x "$out"
EOF
    cat > "$_srv_root/bin/clang" <<'EOF'
#!/bin/sh
[ "$#" -eq 4 ] && [ "$1" = -O2 ] && [ "$3" = -o ] || exit 1
case "$2" in benchmarks/*/baseline.c) ;; *) exit 1 ;; esac
printf '#!/bin/sh\n%s\n' "${STUB_C_BODY:-echo ok}" > "$4"
chmod +x "$4"
EOF
    cat > "$_srv_root/bin/valgrind" <<'EOF'
#!/bin/sh
out=
while [ "$#" -gt 0 ]; do
    case "$1" in
        --cachegrind-out-file=*) out=${1#--cachegrind-out-file=}; shift ;;
        --*) shift ;;
        *) break ;;
    esac
done
[ -n "$out" ] || exit 1
ir=100
[ ! -f "$0.ir" ] || ir=$(cat "$0.ir")
printf 'events: Ir\nsummary: %s\n' "$ir" > "$out"
exec "$@"
EOF
    chmod +x "$_srv_root/bin/compiler" "$_srv_root/bin/clang" "$_srv_root/bin/valgrind"

    _srv_script="$_srv_root/scripts/measure-instruction-counts.sh"
    _srv_out="$_srv_root/target/selector-out"
    _srv_log="$_srv_root/compiler.log"
    _srv_invoke() {
        _si_outfile=$1
        shift
        set +e
        env -u TYPELISP_IR_CASES -u TYPELISP_IR_FILTER -u TYPELISP_IR_OUT \
            -u TYPELISP_BIN TYPELISP_IR_SELF_STAGE2=0 STUB_COMPILER_LOG="$_srv_log" \
            STUB_C_BODY="${_srv_c_body:-}" STUB_TL_BODY="${_srv_tl_body:-}" \
            PATH="$_srv_root/bin:$PATH" \
            /bin/sh "$_srv_script" "$@" >"$_si_outfile" 2>&1
        _si_status=$?
        set -e
    }
    _srv_expect_invalid() {
        _sri_label=$1
        _sri_expect=$2
        shift 2
        : > "$_srv_log"
        rm -rf -- "$_srv_out"
        mkdir -p "$_srv_out"
        printf 'sentinel\n' > "$_srv_out/sentinel"
        _srv_invoke "$_srv_root/out-$_sri_label.log" --benchmarks-only --runs 1 \
            --output "$_srv_out" "$@" "$_srv_root/bin/compiler"
        if [ "$_si_status" -eq 0 ]; then
            cat "$_srv_root/out-$_sri_label.log" >&2
            fail "selector self-test: accepted invalid selection $_sri_label"
        fi
        if ! grep -F -- "$_sri_expect" "$_srv_root/out-$_sri_label.log" >/dev/null; then
            cat "$_srv_root/out-$_sri_label.log" >&2
            fail "selector self-test: $_sri_label diagnostic missing '$_sri_expect'"
        fi
        if [ -s "$_srv_log" ]; then
            cat "$_srv_log" >&2
            fail "selector self-test: $_sri_label invoked compiler"
        fi
        [ -f "$_srv_out/sentinel" ] ||
            fail "selector self-test: $_sri_label reset output directory before validation"
    }
    _srv_expect_valid() {
        _srv_label=$1
        _srv_expected_names=$2
        shift 2
        : > "$_srv_log"
        rm -rf -- "$_srv_out"
        _srv_invoke "$_srv_root/out-$_srv_label.log" --benchmarks-only --runs 1 \
            --output "$_srv_out" "$@" "$_srv_root/bin/compiler"
        if [ "$_si_status" -ne 0 ]; then
            cat "$_srv_root/out-$_srv_label.log" >&2
            fail "selector self-test: valid selection $_srv_label failed"
        fi
        _srv_expected_count=$(printf '%s\n' $_srv_expected_names | wc -l | tr -d ' ')
        _srv_got_count=$(wc -l < "$_srv_log" | tr -d ' ')
        if [ "$_srv_got_count" -ne "$_srv_expected_count" ]; then
            cat "$_srv_log" >&2
            fail "selector self-test: $_srv_label ran $_srv_got_count cases, want $_srv_expected_count"
        fi
        for _srv_name in $_srv_expected_names; do
            _srv_hits=$(grep -cF "benchmarks/$_srv_name/bench.tl" "$_srv_log" || true)
            if [ "$_srv_hits" -ne 1 ]; then
                cat "$_srv_log" >&2
                fail "selector self-test: $_srv_label ran $_srv_name $_srv_hits times, want 1"
            fi
        done
    }

    _srv_expect_valid singleton "x" --cases x
    _srv_expect_valid multi "x y" --cases x,y
    _srv_expect_valid exact-filter "x" --cases x --filter x
    _srv_expect_valid filter-substring "x x_extra" --filter x
    _srv_expect_valid dotted "foo.bar" --cases foo.bar
    _srv_expect_valid unflagged "x x_extra y foo.bar"
    _srv_expect_valid parallel "x y" --cases x,y --jobs 2
    awk -F '\t' '
        $1 == "benchmark/typelisp" && $3 == 100 { rows = rows " " $2 }
        END { exit NR == 3 && rows == " x y" ? 0 : 1 }
    ' "$_srv_out/summary.tsv" || fail "selector self-test: summary.tsv is not one TypeLisp row per case"
    _srv_expect_invalid mixed-known-unknown "ghost" --cases x,ghost
    _srv_expect_invalid all-unknown "ghost" --cases ghost,other
    _srv_expect_invalid empty-list "<empty>" --cases ""
    _srv_expect_invalid comma-only "<empty>" --cases ","
    _srv_expect_invalid leading-comma "<empty>" --cases ,x
    _srv_expect_invalid trailing-comma "<empty>" --cases x,
    _srv_expect_invalid empty-segment "<empty>" --cases x,,y
    _srv_expect_invalid malformed "x//y" --cases x//y
    _srv_expect_invalid path-parent "invalid --cases selector '..': path-like or hidden name" --cases ..
    _srv_expect_invalid path-slash "invalid --cases selector 'foo//bar': characters outside [A-Za-z0-9_.-]" --cases foo//bar
    _srv_expect_invalid path-hidden "invalid --cases selector '.hidden': path-like or hidden name" --cases .hidden
    _srv_expect_invalid duplicate "duplicate selector 'x'" --cases x,x
    _srv_expect_invalid filter-mismatch "exact benchmark case y is excluded by --filter" \
        --cases x,y --filter x
    _srv_expect_invalid missing-baseline "selected benchmark x_nobase has bench.tl but no baseline.c" \
        --cases x_nobase

    # A C or TypeLisp program with another stdout, stderr or exit status fails
    # its case, also when a parallel worker finds it.
    _srv_expect_mismatch() {
        _srm_label=$1
        _srv_invoke "$_srv_root/out-$_srm_label.log" --benchmarks-only --runs 1 \
            --output "$_srv_out" --cases x,y --jobs "$2" "$_srv_root/bin/compiler"
        if [ "$_si_status" -eq 0 ] ||
            ! grep -F 'observable output differs: benchmark x TypeLisp vs C' "$_srv_root/out-$_srm_label.log" >/dev/null; then
            cat "$_srv_root/out-$_srm_label.log" >&2
            fail "parity self-test: $_srm_label was not reported"
        fi
    }
    _srv_c_body='echo wrong'
    _srv_expect_mismatch c-stdout 1
    _srv_c_body='echo ok; echo wrong >&2'
    _srv_expect_mismatch c-stderr 1
    _srv_c_body='echo ok; exit 3'
    _srv_expect_mismatch c-status 2
    _srv_c_body=
    _srv_tl_body='echo wrong'
    _srv_expect_mismatch typelisp-stdout 2
    _srv_tl_body=
    echo "[ir-count] TypeLisp/C parity self-test passed"

    # A program always executes instructions, so a zero count is a broken run.
    for _srv_ir in 0 00; do
        echo "$_srv_ir" > "$_srv_root/bin/valgrind.ir"
        _srv_invoke "$_srv_root/out-zero-count.log" --benchmarks-only --runs 1 \
            --output "$_srv_out" --cases x "$_srv_root/bin/compiler"
        if [ "$_si_status" -eq 0 ] ||
            ! grep -F "Ir is not a positive count for benchmark/typelisp/x run 1: $_srv_ir" \
                "$_srv_root/out-zero-count.log" >/dev/null; then
            cat "$_srv_root/out-zero-count.log" >&2
            fail "zero-count self-test: Ir $_srv_ir was not rejected"
        fi
    done
    rm "$_srv_root/bin/valgrind.ir"
    echo "[ir-count] zero-count self-test passed"

    _srv_standard=$(benchmark_ci_case_csv "$ROOT" instruction-main) ||
        fail "selector self-test: cannot read instruction-main cases"
    _srv_heavy=$(benchmark_ci_case_csv "$ROOT" instruction-heavy) ||
        fail "selector self-test: cannot read instruction-heavy cases"
    _srv_discovered=$(benchmark_discover_cases "$ROOT") ||
        fail "selector self-test: cannot discover benchmark cases"
    benchmark_selector_validate --cases "$_srv_standard" "$_srv_discovered" ||
        fail "selector self-test: standard instruction list rejected"
    benchmark_selector_validate --cases "$_srv_heavy" "$_srv_discovered" ||
        fail "selector self-test: heavy instruction list rejected"
    echo "[ir-count] selector validation self-test passed"
}

measure_self_compile() {
    asm="$WORKDIR/bin/self-compile.opt$OPT_LEVEL.s"
    SDE=$(sh scripts/fetch-sde.sh "${TYPELISP_SDE_CACHE:-target/sde}" "$WORKDIR/sde") ||
        fail "self_compile needs the pinned Intel SDE (scripts/fetch-sde.sh)"
    measure_repeated self_compile "compile_cli_opt$OPT_LEVEL" 1 run_sde_icount \
        "$COMPILER" compile src/main.tl -o "$asm" \
        --target "$NL_BOOTSTRAP_TARGET" \
        $(native_target_cfg_args) \
        --stdlib-root stdlib \
        --stdlib-root src \
        --opt-level "$OPT_LEVEL"
    [ -s "$asm" ] || fail "self-compile did not write assembly: $asm"
    if [ "$COMPILER_CACHE_MISSES" -eq 1 ]; then
        bench_compiler_cache_measure self_compile "compile_cli_opt$OPT_LEVEL" "$OPT_LEVEL" stdlib+src \
            "$RUNS" \
            "$COMPILER" compile src/main.tl -o "$WORKDIR/bin/self-compile.cache.opt$OPT_LEVEL.s" \
            --target "$NL_BOOTSTRAP_TARGET" \
            $(native_target_cfg_args) \
            --stdlib-root stdlib \
            --stdlib-root src \
            --opt-level "$OPT_LEVEL" ||
            fail "self_compile compiler cache-miss measurement failed"
    fi
}

if [ "$SELF_TEST" -eq 1 ]; then
    run_observable_output_self_test
    run_self_compile_overlay_self_test
    run_selector_validation_self_test
    exit 0
fi

echo "[ir-count] compiler: $COMPILER"
if [ "$MEASURE_BENCHMARKS" -eq 1 ]; then
    echo "[ir-count] TypeLisp benchmark opt-level: $BENCH_OPT_LEVEL"
    echo "[ir-count] C benchmark compiler: clang -O2 (output parity only)"
fi
echo "[ir-count] output: $WORKDIR"
echo "[ir-count] runs per case: $RUNS"
if [ -n "$CASES" ]; then
    echo "[ir-count] exact benchmark cases: $CASES"
fi

if [ "$MEASURE_BENCHMARKS" -eq 1 ]; then
    measure_benchmarks
fi

if [ "$MEASURE_SELF_COMPILE" -eq 1 ]; then
    measure_self_compile
fi

echo "[ir-count] runs: $RUNS_TSV"
echo "[ir-count] summary: $SUMMARY_TSV"
cat "$SUMMARY_TSV"
if [ "$COMPILER_CACHE_MISSES" -eq 1 ]; then
    echo "[ir-count] compiler cache metadata: $WORKDIR/compiler-cache-metadata.tsv"
    echo "[ir-count] compiler cache runs: $WORKDIR/compiler-cache-runs.tsv"
    echo "[ir-count] compiler cache summary: $WORKDIR/compiler-cache-summary.tsv"
fi
