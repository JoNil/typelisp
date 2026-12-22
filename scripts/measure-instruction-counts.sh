#!/usr/bin/env sh
set -eu

# measure-instruction-counts.sh - local Linux instruction counts.
#
# This is a repeatable measurement harness, not a CI gate. It records executed
# instructions of the full process: the Cachegrind `Ir` event for TypeLisp
# benchmark binaries and their clang -O2 C baselines, and the pinned Intel SDE's
# `-icount` for a compiler self-compile command. Benchmark measurements also require
# exact stdout, stderr, and exit-status parity across implementations and runs.
# TypeLisp benchmark rows reproduce
# across supported WSL/Linux and CI hosts. The full-process self_compile
# absolute count is environment-specific; compare two trees back to back on one
# host and use their delta. C baselines start Cachegrind instrumentation at the
# C `main` boundary through benchmarks/cachegrind-region.c, excluding the
# dynamically linked PIE startup path whose exact count varies across supported
# local/CI loader environments.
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
#
# The `--c-scalar` mode (env TYPELISP_IR_MEASURE_C_SCALAR=1) additionally
# builds each C baseline with clang vectorization disabled
# (-fno-vectorize -fno-slp-vectorize) and measures it as
# `benchmark/c-scalar/<name>`, a scalar-fair comparison point alongside the
# auto-vectorized clang -O2 baseline. It remains opt-in for ad-hoc measurement;
# check-instruction-counts.sh enables it for the per-PR scalar gate.
#
# The `--c-fma` mode (opt-in, informational, never enabled by CI or
# check-instruction-counts.sh) additionally builds each C baseline with
# `clang -O2 -mavx2 -mfma -mno-avx512f -ffp-contract=fast` and measures it as
# `benchmark/c-fma/<name>`, checking exit status and stderr parity against
# TypeLisp (allowing FP-rounding stdout differences vs TypeLisp while keeping
# self-parity across `c-fma`'s own Cachegrind and `--cycles` runs) and keeping
# `c-fma` out of `c-provenance.json`.
#
# The `--c-o3` and `--c-o3-v3` modes (opt-in, local-only, never enabled by CI
# or check-instruction-counts.sh) additionally build each C baseline with
# `clang -O3 -march=x86-64 -ffp-contract=off` (`benchmark/c-o3/<name>`) and
# `clang -O3 -march=x86-64-v3 -ffp-contract=off` (`benchmark/c-o3-v3/<name>`).
# Both require exact exit status, stdout, and stderr parity against TypeLisp
# (never relaxing FP parity) and stay out of `c-provenance.json`.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

RUNS=${TYPELISP_IR_RUNS:-3}
JOBS=${TYPELISP_IR_JOBS:-1}
CYCLES=0
COMPILER_CACHE_MISSES=0
CYCLE_RUNS=5
CPU=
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
C_OPT=-O2
C_SCALAR=${TYPELISP_IR_MEASURE_C_SCALAR:-0}
C_FMA=0
C_O3=0
C_O3_V3=0
MEASURE_BENCHMARKS=1
MEASURE_SELF_COMPILE=1
SELF_TEST=0
SDE_CHIP=-hsw
C_REGION_MAIN=typelisp_instruction_count_benchmark_main
C_REGION_WRAPPER="$ROOT/benchmarks/cachegrind-region.c"
C_REGION_SELF_TEST="$ROOT/benchmarks/cachegrind-region-self-test.c"

usage() {
    cat <<'EOF'
usage: scripts/measure-instruction-counts.sh [options] [typelisp-seed]

Options:
  --runs N              Repeated counted runs per case (default: 3)
  --jobs N              Parallel benchmark worker count (default: 1)
  --cycles              Also measure whole-process perf stat user hardware
                        counters (cycles, instructions, branches, misses)
  --compiler-cache-misses
                        Measure cache misses of the self_compile compiler
                        invocation only (opt-in)
  --cycle-runs N        Native samples per binary with --cycles (default: 5)
  --cpu N               Pin native --cycles runs to logical CPU N via taskset
  --filter TEXT         Run benchmark names containing TEXT
  --cases LIST          Run exact comma-separated benchmark names
  --output DIR          Output root (default: target/instruction-counts)
  --opt-level N         Self-compile opt level 0, 1, or 2 (default: 1)
                        (benchmark binaries always build at opt-level 2)
  --benchmarks-only     Measure benchmark binaries only
  --self-compile-only   Measure compiler self-compile only
  --skip-benchmarks     Do not measure benchmark binaries
  --skip-self-compile   Do not measure compiler self-compile
  --c-scalar            Also build each C baseline with clang vectorization
                        disabled (-fno-vectorize -fno-slp-vectorize) and
                        measure it as benchmark/c-scalar/<name> (opt-in)
  --c-fma               Also build each C baseline with AVX2+FMA contraction
                        (-mavx2 -mfma -mno-avx512f -ffp-contract=fast) and
                        measure it as benchmark/c-fma/<name> (opt-in,
                        informational; excluded from c-provenance.json)
  --c-o3                Also build each C baseline with
                        -O3 -march=x86-64 -ffp-contract=off and measure it as
                        benchmark/c-o3/<name> (opt-in, local-only; exact
                        parity; excluded from c-provenance.json)
  --c-o3-v3             Also build each C baseline with
                        -O3 -march=x86-64-v3 -ffp-contract=off and measure it
                        as benchmark/c-o3-v3/<name> (opt-in, local-only; exact
                        parity; excluded from c-provenance.json)
  --self-test           Verify the C measured region, observable-output parity,
                        and ratio reports; does not require a TypeLisp compiler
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
  TYPELISP_IR_MEASURE_C_SCALAR
                        Default --c-scalar (0 or 1; also measure a scalar,
                        vectorization-disabled C baseline)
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
        --cycles)
            CYCLES=1
            shift
            ;;
        --compiler-cache-misses)
            COMPILER_CACHE_MISSES=1
            shift
            ;;
        --cycle-runs)
            [ "$#" -ge 2 ] || { echo "missing value for --cycle-runs" >&2; exit 2; }
            CYCLE_RUNS=$2
            shift 2
            ;;
        --cpu)
            [ "$#" -ge 2 ] || { echo "missing value for --cpu" >&2; exit 2; }
            CPU=$2
            shift 2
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
        --c-scalar)
            C_SCALAR=1
            shift
            ;;
        --c-fma)
            C_FMA=1
            shift
            ;;
        --c-o3)
            C_O3=1
            shift
            ;;
        --c-o3-v3)
            C_O3_V3=1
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

if [ "$CYCLES" -eq 1 ] && [ "$JOBS" -gt 1 ]; then
    echo "[ir-count] note: --cycles disables parallel workers; running with --jobs 1" >&2
    JOBS=1
fi
if [ "$SELF_TEST" -eq 0 ] && [ -n "$CPU" ]; then
    case "$CPU" in
        *[!0-9]*)
            echo "--cpu must be a non-negative integer: $CPU" >&2
            exit 2
            ;;
    esac
    if [ "$CYCLES" -eq 0 ]; then
        echo "--cpu requires --cycles" >&2
        exit 2
    fi
fi
ROTATE_CYCLES=0
if [ "$CYCLES" -eq 1 ] && { [ "$C_O3" -eq 1 ] || [ "$C_O3_V3" -eq 1 ]; }; then
    ROTATE_CYCLES=1
fi

case "$OPT_LEVEL" in
    0 | 1 | 2) ;;
    *)
        echo "--opt-level must be 0, 1, or 2: $OPT_LEVEL" >&2
        exit 2
        ;;
esac

case "$C_SCALAR" in
    0 | 1) ;;
    *)
        echo "TYPELISP_IR_MEASURE_C_SCALAR must be 0 or 1: $C_SCALAR" >&2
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

if [ "$CYCLES" -eq 1 ] || [ "$COMPILER_CACHE_MISSES" -eq 1 ] || [ "$MEASURE_BENCHMARKS" -eq 1 ]; then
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
if [ "$MEASURE_BENCHMARKS" -eq 1 ] || [ "$COMPILER_CACHE_MISSES" -eq 1 ] || [ "$SELF_TEST" -eq 1 ]; then
    tools="valgrind $tools"
fi
if [ "$MEASURE_SELF_COMPILE" -eq 1 ]; then tools="setarch $tools"; fi
for tool in $tools; do
    command -v "$tool" >/dev/null 2>&1 || {
        echo "missing tool: $tool" >&2
        exit 1
    }
done
VALGRIND=$(command -v valgrind || true)
if [ "$MEASURE_BENCHMARKS" -eq 1 ] || [ "$SELF_TEST" -eq 1 ]; then
    # self_compile fallbacks overlay only the SC_PROCEDURE_FILES onto an
    # older checkout. Its measurement must not load C-only files or tools.
    . "$ROOT/scripts/lib-c-provenance.sh"
    for tool in clang jq sha256sum ldd; do
        command -v "$tool" >/dev/null 2>&1 || fail "missing C baseline tool: $tool"
    done
    [ -f "$C_REGION_WRAPPER" ] || fail "missing C measured-region wrapper: $C_REGION_WRAPPER"
fi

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
RATIOS_TSV="$WORKDIR/ratios.tsv"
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

status_and_stderr_match() {
    _ssm_left_status=$1
    _ssm_left_stderr=$2
    _ssm_right_status=$3
    _ssm_right_stderr=$4

    [ "$_ssm_left_status" = "$_ssm_right_status" ] &&
        cmp -s "$_ssm_left_stderr" "$_ssm_right_stderr"
}

assert_status_and_stderr_match() {
    _assm_label=$1
    shift
    if status_and_stderr_match "$@"; then
        return 0
    fi

    echo "[ir-count] exit status or stderr differs: $_assm_label" >&2
    echo "[ir-count] left:  status=$1 stderr=$2" >&2
    echo "[ir-count] right: status=$3 stderr=$4" >&2
    if command -v diff >/dev/null 2>&1; then
        diff -u "$2" "$4" >&2 || true
    fi
    exit 1
}

run_cachegrind() {
    kind=$1
    name=$2
    run=$3
    instr_at_start=$4
    shift 4
    safe="$WORKDIR/logs/$(bench_safe_name "$kind-$name-$run")"
    bench_cachegrind "$kind/$name run $run" "$safe.cachegrind.out" "$safe.stdout" "$safe.stderr" \
        env -i LC_ALL=C "$VALGRIND" \
        --quiet --tool=cachegrind --instr-at-start="$instr_at_start" \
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
#   COUNTER is `sde`, or Cachegrind's --instr-at-start value (yes or no).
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
        case "$counter" in
            sde) run_sde_icount "$kind" "$name" "$run" "$@" ;;
            *) run_cachegrind "$kind" "$name" "$run" "$counter" "$@" ;;
        esac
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

build_c_region_self_test() {
    _crst_label=$2
    bin="$WORKDIR/bin/c-region-$2"
    set -- clang "$C_OPT" \
        "-DTYPELISP_IR_STARTUP_ITERATIONS=$1" \
        "-Dmain=$C_REGION_MAIN" \
        "$C_REGION_SELF_TEST" "$C_REGION_WRAPPER" \
        -o "$bin"
    bench_build "$bin" "$WORKDIR/logs/c-region-$_crst_label.build.stdout" "$WORKDIR/logs/c-region-$_crst_label.build.stderr" \
        "unsupported C measured-region toolchain: clang must find valgrind/cachegrind.h" \
        "$@"
    c_provenance_build "$@"
    C_REGION_SELF_TEST_BIN=$bin
}

run_c_region_self_test() {
    [ -f "$C_REGION_SELF_TEST" ] || fail "missing C measured-region self-test: $C_REGION_SELF_TEST"
    c_provenance_init

    build_c_region_self_test 1 short-startup
    short_bin=$C_REGION_SELF_TEST_BIN
    build_c_region_self_test 100000 long-startup
    long_bin=$C_REGION_SELF_TEST_BIN

    run_cachegrind "self-test/c-region" short-startup 1 no "$short_bin"
    short_ir=$BENCH_IR
    run_cachegrind "self-test/c-region" long-startup 1 no "$long_bin"
    long_ir=$BENCH_IR
    run_cachegrind "self-test/c-region" long-startup-repeat 1 no "$long_bin"
    repeat_ir=$BENCH_IR

    [ "$short_ir" -gt 0 ] || {
        fail "unsupported Cachegrind measured-region environment: start instrumentation request recorded zero instructions"
    }
    [ "$short_ir" = "$long_ir" ] || {
        fail "C measured region includes startup work: short=$short_ir long=$long_ir"
    }
    [ "$long_ir" = "$repeat_ir" ] || {
        fail "C measured region is not reproducible: first=$long_ir repeat=$repeat_ir"
    }
    first=$repeat_ir
    c_provenance_row benchmark/c c-region-self-test "$long_bin" "$C_REGION_SELF_TEST" "$WORKDIR/no-metadata"
    c_provenance_complete
    echo "[ir-count] C measured-region self-test passed: Ir=$short_ir"
}

# build_measured IMPL INSTR_AT_START NAME BIN MESSAGE COMMAND...: build BIN
# with COMMAND (failing with MESSAGE), then measure it as benchmark/IMPL/NAME
# with the benchmark's arguments.
build_measured() {
    impl=$1
    instr_at_start=$2
    name=$3
    bin=$4
    msg=$5
    shift 5
    safe="$WORKDIR/logs/$(bench_safe_name "benchmark-$impl-$name")"
    echo "[ir-count] build benchmark/$impl $name"
    bench_build "$bin" "$safe.build.stdout" "$safe.build.stderr" "$msg" "$@"
    case "$impl" in c | c-scalar) c_provenance_build "$@" ;; esac
    # shellcheck disable=SC2086
    measure_repeated "benchmark/$impl" "$name" 0 "$instr_at_start" "$bin" $bench_args
    if [ "$CYCLES" -eq 1 ]; then
        if [ "$ROTATE_CYCLES" -eq 1 ]; then
            printf '%s\t%s\t%s\t%s\t%s\t%s\n' \
                "$impl" "$LAST_SUMMARY_STATUS" "$LAST_SUMMARY_STDOUT" \
                "$LAST_SUMMARY_STDERR" "$bin" "$bench_args" \
                >> "$CYCLE_LEGS_FILE"
        elif [ -n "$CPU" ]; then
            # shellcheck disable=SC2086
            bench_cycles_measure --cpu "$CPU" "$name" default "$impl" "$LAST_SUMMARY_STATUS" \
                "$LAST_SUMMARY_STDOUT" "$LAST_SUMMARY_STDERR" "$bin" $bench_args
        else
            # shellcheck disable=SC2086
            bench_cycles_measure "$name" default "$impl" "$LAST_SUMMARY_STATUS" \
                "$LAST_SUMMARY_STDOUT" "$LAST_SUMMARY_STDERR" "$bin" $bench_args
        fi
    fi
    case "$impl" in
        c | c-scalar)
            # Match the existing argument splitting used for measurement.
            # shellcheck disable=SC2086
            c_provenance_row "benchmark/$impl" "$name" "$bin" "$baseline_c" "$dir/optimization.tsv" $bench_args
            ;;
    esac
}

build_benchmark_pair() {
    bench_tl=$1
    name=$2
    dir=$(dirname "$bench_tl")
    baseline_c="$dir/baseline.c"
    out="$WORKDIR/bin/$name"
    wrapper="(the measured-region wrapper requires valgrind/cachegrind.h)"
    CYCLE_LEGS_FILE="$WORKDIR/logs/$(bench_safe_name "cycle-legs-$name").tsv"
    if [ "$ROTATE_CYCLES" -eq 1 ]; then
        : > "$CYCLE_LEGS_FILE"
    fi

    [ -f "$baseline_c" ] || fail "selected benchmark $name has bench.tl but no baseline.c"
    bench_metadata "$dir/optimization.tsv"
    bench_args=$BENCH_ARGS

    build_measured typelisp yes "$name" "$out.typelisp" "failed to build benchmark $name" \
        "$COMPILER" build "$bench_tl" -o "$out.typelisp" \
        --target "$NL_BOOTSTRAP_TARGET" \
        --opt-level "$BENCH_OPT_LEVEL" \
        --stdlib-root stdlib \
        --stdlib-root src
    TL_STATUS=$LAST_SUMMARY_STATUS
    TL_STDOUT=$LAST_SUMMARY_STDOUT
    TL_STDERR=$LAST_SUMMARY_STDERR
    build_measured c no "$name" "$out.c" "failed to build C benchmark $name $wrapper" \
        clang "$C_OPT" \
        "-Dmain=$C_REGION_MAIN" \
        "$baseline_c" "$C_REGION_WRAPPER" \
        -o "$out.c"
    assert_observable_outputs_match \
        "benchmark $name TypeLisp vs auto-vectorized C" \
        "$TL_STATUS" "$TL_STDOUT" "$TL_STDERR" \
        "$LAST_SUMMARY_STATUS" "$LAST_SUMMARY_STDOUT" "$LAST_SUMMARY_STDERR"
    if [ "$C_SCALAR" -eq 1 ]; then
        build_measured c-scalar no "$name" "$out.c-scalar" "failed to build scalar C benchmark $name $wrapper" \
            clang "$C_OPT" -fno-vectorize -fno-slp-vectorize \
            "-Dmain=$C_REGION_MAIN" \
            "$baseline_c" "$C_REGION_WRAPPER" \
            -o "$out.c-scalar"
        assert_observable_outputs_match \
            "benchmark $name TypeLisp vs scalar C" \
            "$TL_STATUS" "$TL_STDOUT" "$TL_STDERR" \
            "$LAST_SUMMARY_STATUS" "$LAST_SUMMARY_STDOUT" "$LAST_SUMMARY_STDERR"
        echo "[ir-count] benchmark $name observable output matches across TypeLisp, C, and scalar C"
    else
        echo "[ir-count] benchmark $name observable output matches across TypeLisp and C"
    fi
    if [ "$C_FMA" -eq 1 ]; then
        build_measured c-fma no "$name" "$out.c-fma" "failed to build AVX2+FMA C benchmark $name $wrapper" \
            clang "$C_OPT" -mavx2 -mfma -mno-avx512f -ffp-contract=fast \
            "-Dmain=$C_REGION_MAIN" \
            "$baseline_c" "$C_REGION_WRAPPER" \
            -o "$out.c-fma"
        assert_status_and_stderr_match \
            "benchmark $name TypeLisp vs AVX2+FMA C" \
            "$TL_STATUS" "$TL_STDERR" \
            "$LAST_SUMMARY_STATUS" "$LAST_SUMMARY_STDERR"
        if cmp -s "$TL_STDOUT" "$LAST_SUMMARY_STDOUT"; then
            echo "[ir-count] benchmark $name AVX2+FMA C matches TypeLisp exit status, stderr, and stdout"
        else
            echo "[ir-count] benchmark $name AVX2+FMA C matches TypeLisp exit status and stderr (stdout differs due to FMA contraction)"
        fi
    fi
    if [ "$C_O3" -eq 1 ]; then
        build_measured c-o3 no "$name" "$out.c-o3" "failed to build -O3 C benchmark $name $wrapper" \
            clang -O3 -march=x86-64 -ffp-contract=off \
            "-Dmain=$C_REGION_MAIN" \
            "$baseline_c" "$C_REGION_WRAPPER" \
            -o "$out.c-o3"
        assert_observable_outputs_match \
            "benchmark $name TypeLisp vs -O3 C" \
            "$TL_STATUS" "$TL_STDOUT" "$TL_STDERR" \
            "$LAST_SUMMARY_STATUS" "$LAST_SUMMARY_STDOUT" "$LAST_SUMMARY_STDERR"
        echo "[ir-count] benchmark $name -O3 C matches TypeLisp exit status, stderr, and stdout"
    fi
    if [ "$C_O3_V3" -eq 1 ]; then
        build_measured c-o3-v3 no "$name" "$out.c-o3-v3" "failed to build -O3 x86-64-v3 C benchmark $name $wrapper" \
            clang -O3 -march=x86-64-v3 -ffp-contract=off \
            "-Dmain=$C_REGION_MAIN" \
            "$baseline_c" "$C_REGION_WRAPPER" \
            -o "$out.c-o3-v3"
        assert_observable_outputs_match \
            "benchmark $name TypeLisp vs -O3 x86-64-v3 C" \
            "$TL_STATUS" "$TL_STDOUT" "$TL_STDERR" \
            "$LAST_SUMMARY_STATUS" "$LAST_SUMMARY_STDOUT" "$LAST_SUMMARY_STDERR"
        echo "[ir-count] benchmark $name -O3 x86-64-v3 C matches TypeLisp exit status, stderr, and stdout"
    fi
    if [ "$ROTATE_CYCLES" -eq 1 ]; then
        if [ -n "$CPU" ]; then
            bench_cycles_measure_rotated --cpu "$CPU" "$name" default "$CYCLE_LEGS_FILE"
        else
            bench_cycles_measure_rotated "$name" default "$CYCLE_LEGS_FILE"
        fi
    fi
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
            build_benchmark_pair "$bench_tl" "$name"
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
            printf '{"rows":{}}\n' > "$_mb_cdir/c-provenance.json"
            RUNS_TSV="$_mb_cdir/runs.tsv"
            SUMMARY_TSV="$_mb_cdir/summary.tsv"
            C_PROVENANCE="$_mb_cdir/c-provenance.json"
            C_PROVENANCE_BUILD_ARGV="$_mb_cdir/c-build-argv.json"
            build_benchmark_pair "$bench_tl" "$name" > "$_mb_cdir/worker.log" 2>&1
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

    set --
    while IFS="$(printf '\t')" read -r _bench_tl name; do
        _mb_cdir="$_mb_cases_dir/$name"
        cat "$_mb_cdir/runs.tsv" >> "$RUNS_TSV"
        cat "$_mb_cdir/summary.tsv" >> "$SUMMARY_TSV"
        set -- "$@" "$_mb_cdir/c-provenance.json"
    done < "$_mb_order"
    c_provenance_merge_rows "$C_PROVENANCE" "$@"
}

generate_benchmark_ratios() {
    summary=$1
    output=$2
    require_scalar=$3
    require_fma=${4:-0}
    require_o3=${5:-0}
    require_o3_v3=${6:-0}
    awk -F '\t' -v require_scalar="$require_scalar" -v require_fma="$require_fma" \
        -v require_o3="$require_o3" -v require_o3_v3="$require_o3_v3" '
        function problem(message) {
            print "[ir-count] " message > "/dev/stderr"
            failed = 1
        }
        NR == 1 {
            if ($0 != "kind\tname\tir_count\tmin_ir\tmax_ir\truns\tstable") {
                problem("invalid summary header for ratio report")
            }
            next
        }
        $1 == "benchmark/typelisp" ||
        $1 == "benchmark/c" ||
        $1 == "benchmark/c-scalar" ||
        $1 == "benchmark/c-fma" ||
        $1 == "benchmark/c-o3" ||
        $1 == "benchmark/c-o3-v3" {
            implementation = $1
            sub(/^benchmark\//, "", implementation)
            key = implementation SUBSEP $2
            if (seen[key]++) {
                problem("duplicate summary row for " $1 "/" $2)
                next
            }
            if ($3 !~ /^[0-9]+$/ || ($3 + 0) <= 0 || $7 != 1) {
                problem("invalid or unstable summary row for " $1 "/" $2)
                next
            }
            count[key] = $3
            if (implementation == "typelisp") {
                benchmark_order[++benchmark_count] = $2
                typelisp_seen[$2] = 1
            } else {
                comparison_seen[$2] = 1
                if (implementation == "c-fma") fma_seen = 1
                if (implementation == "c-o3") o3_seen = 1
                if (implementation == "c-o3-v3") o3_v3_seen = 1
            }
        }
        END {
            has_fma = (require_fma == 1 || fma_seen == 1)
            has_o3 = (require_o3 == 1 || o3_seen == 1)
            has_o3_v3 = (require_o3_v3 == 1 || o3_v3_seen == 1)
            header = "benchmark" OFS "typelisp_ir" OFS "clang_auto_ir" OFS \
                "clang_scalar_ir" OFS "typelisp_over_clang_auto_x" OFS \
                "typelisp_over_clang_scalar_x"
            if (has_fma) header = header OFS "clang_fma_ir" OFS "typelisp_over_clang_fma_x"
            if (has_o3) header = header OFS "clang_o3_ir" OFS "typelisp_over_clang_o3_x"
            if (has_o3_v3) header = header OFS "clang_o3_v3_ir" OFS "typelisp_over_clang_o3_v3_x"
            print header
            for (i = 1; i <= benchmark_count; i++) {
                benchmark = benchmark_order[i]
                tl = count["typelisp" SUBSEP benchmark]
                auto = count["c" SUBSEP benchmark]
                scalar = count["c-scalar" SUBSEP benchmark]
                fma = count["c-fma" SUBSEP benchmark]
                o3 = count["c-o3" SUBSEP benchmark]
                o3_v3 = count["c-o3-v3" SUBSEP benchmark]
                valid = 1
                if (auto == "") {
                    problem("missing auto-vectorized clang row for " benchmark)
                    valid = 0
                }
                if (require_scalar == 1 && scalar == "") {
                    problem("missing scalar-fair clang row for " benchmark)
                    valid = 0
                }
                if (require_fma == 1 && fma == "") {
                    problem("missing AVX2+FMA clang row for " benchmark)
                    valid = 0
                }
                if (require_o3 == 1 && o3 == "") {
                    problem("missing -O3 clang row for " benchmark)
                    valid = 0
                }
                if (require_o3_v3 == 1 && o3_v3 == "") {
                    problem("missing -O3 x86-64-v3 clang row for " benchmark)
                    valid = 0
                }
                if (valid) {
                    auto_ratio = sprintf("%.6f", (tl + 0.0) / auto)
                    scalar_col = (scalar == "" ? "-" : scalar)
                    scalar_ratio = (scalar == "" ? "-" : sprintf("%.6f", (tl + 0.0) / scalar))
                    row = benchmark OFS tl OFS auto OFS scalar_col OFS auto_ratio OFS scalar_ratio
                    if (has_fma) {
                        fma_col = (fma == "" ? "-" : fma)
                        fma_ratio = (fma == "" ? "-" : sprintf("%.6f", (tl + 0.0) / fma))
                        row = row OFS fma_col OFS fma_ratio
                    }
                    if (has_o3) {
                        o3_col = (o3 == "" ? "-" : o3)
                        o3_ratio = (o3 == "" ? "-" : sprintf("%.6f", (tl + 0.0) / o3))
                        row = row OFS o3_col OFS o3_ratio
                    }
                    if (has_o3_v3) {
                        o3_v3_col = (o3_v3 == "" ? "-" : o3_v3)
                        o3_v3_ratio = (o3_v3 == "" ? "-" : sprintf("%.6f", (tl + 0.0) / o3_v3))
                        row = row OFS o3_v3_col OFS o3_v3_ratio
                    }
                    print row
                }
            }
            for (benchmark in comparison_seen) {
                if (!(benchmark in typelisp_seen)) {
                    problem("comparison row has no TypeLisp row for " benchmark)
                }
            }
            exit failed ? 1 : 0
        }
    ' OFS="$(printf '\t')" "$summary" > "$output"
}

report_realistic_kernel_ir() {
    awk -F '\t' -v OFS="$(printf '\t')" -v cases="$REALISTIC_KERNEL_CASES" '
        BEGIN {
            n = split(cases, names, ",")
            for (i = 1; i <= n; i++) selected[names[i]] = 1
            print "reference", "pairs", "geomean_ir_ratio_x"
        }
        NR == 1 {
            for (i = 1; i <= NF; i++) col[$i] = i
            next
        }
        $1 in selected {
            auto_log += log($2 / $3)
            auto_pairs++
            if ($4 != "-") {
                scalar_log += log($2 / $4)
                scalar_pairs++
            }
            if (col["clang_fma_ir"] && $col["clang_fma_ir"] != "-") {
                fma_log += log($2 / $col["clang_fma_ir"])
                fma_pairs++
            }
            if (col["clang_o3_ir"] && $col["clang_o3_ir"] != "-") {
                o3_log += log($2 / $col["clang_o3_ir"])
                o3_pairs++
            }
            if (col["clang_o3_v3_ir"] && $col["clang_o3_v3_ir"] != "-") {
                o3_v3_log += log($2 / $col["clang_o3_v3_ir"])
                o3_v3_pairs++
            }
        }
        END {
            if (auto_pairs) printf "c\t%d\t%.6f\n", auto_pairs, exp(auto_log / auto_pairs)
            if (scalar_pairs) printf "c-scalar\t%d\t%.6f\n", scalar_pairs, exp(scalar_log / scalar_pairs)
            if (fma_pairs) printf "c-fma\t%d\t%.6f\n", fma_pairs, exp(fma_log / fma_pairs)
            if (o3_pairs) printf "c-o3\t%d\t%.6f\n", o3_pairs, exp(o3_log / o3_pairs)
            if (o3_v3_pairs) printf "c-o3-v3\t%d\t%.6f\n", o3_v3_pairs, exp(o3_v3_log / o3_v3_pairs)
        }
    ' "$RATIOS_TSV" > "$WORKDIR/realistic-kernel-ir-geomeans.tsv"
    echo "[ir-count] realistic-kernel Ir geomeans"
    cat "$WORKDIR/realistic-kernel-ir-geomeans.tsv"
}

run_ratio_self_test() {
    ratio_summary="$WORKDIR/ratio-self-test-summary.tsv"
    ratio_output="$WORKDIR/ratio-self-test.tsv"
    ratio_missing="$WORKDIR/ratio-self-test-missing.tsv"
    printf 'kind\tname\tir_count\tmin_ir\tmax_ir\truns\tstable\n' > "$ratio_summary"
    printf 'benchmark/typelisp\tdemo\t100\t100\t100\t2\t1\n' >> "$ratio_summary"
    printf 'benchmark/c\tdemo\t25\t25\t25\t2\t1\n' >> "$ratio_summary"
    printf 'benchmark/c-scalar\tdemo\t50\t50\t50\t2\t1\n' >> "$ratio_summary"
    printf 'self_compile\tcompile_cli_opt1\t999\t999\t999\t1\t1\n' >> "$ratio_summary"

    generate_benchmark_ratios "$ratio_summary" "$ratio_output" 1 ||
        fail "ratio self-test could not generate paired report"
    awk -F '\t' '
        NR == 1 && NF != 6 { exit 1 }
        $1 == "demo" && $2 == 100 && $3 == 25 && $4 == 50 &&
        $5 == "4.000000" && $6 == "2.000000" && NF == 6 { found = 1 }
        END { exit found ? 0 : 1 }
    ' "$ratio_output" || fail "ratio self-test paired values"

    grep -v '^benchmark/c-scalar' "$ratio_summary" > "$ratio_missing"
    if generate_benchmark_ratios "$ratio_missing" "$ratio_output" 1 2>/dev/null; then
        fail "ratio self-test accepted a missing scalar-fair row"
    fi
    generate_benchmark_ratios "$ratio_missing" "$ratio_output" 0 ||
        fail "ratio self-test rejected optional scalar-fair row"
    awk -F '\t' '
        $1 == "demo" && $2 == 100 && $3 == 25 && $4 == "-" &&
        $5 == "4.000000" && $6 == "-" && NF == 6 { found = 1 }
        END { exit found ? 0 : 1 }
    ' "$ratio_output" || fail "ratio self-test optional values"

    if generate_benchmark_ratios "$ratio_summary" "$ratio_output" 1 1 2>/dev/null; then
        fail "ratio self-test accepted a missing c-fma row"
    fi
    printf 'benchmark/c-fma\tdemo\t20\t20\t20\t2\t1\n' >> "$ratio_summary"
    generate_benchmark_ratios "$ratio_summary" "$ratio_output" 1 1 ||
        fail "ratio self-test could not generate c-fma report"
    awk -F '\t' '
        NR == 1 && ($7 != "clang_fma_ir" || $8 != "typelisp_over_clang_fma_x" || NF != 8) { exit 1 }
        $1 == "demo" && $2 == 100 && $3 == 25 && $4 == 50 &&
        $5 == "4.000000" && $6 == "2.000000" &&
        $7 == 20 && $8 == "5.000000" && NF == 8 { found = 1 }
        END { exit found ? 0 : 1 }
    ' "$ratio_output" || fail "ratio self-test c-fma values"

    if generate_benchmark_ratios "$ratio_summary" "$ratio_output" 1 1 1 2>/dev/null; then
        fail "ratio self-test accepted a missing c-o3 row"
    fi
    if generate_benchmark_ratios "$ratio_summary" "$ratio_output" 1 1 0 1 2>/dev/null; then
        fail "ratio self-test accepted a missing c-o3-v3 row"
    fi
    printf 'benchmark/c-o3\tdemo\t10\t10\t10\t2\t1\n' >> "$ratio_summary"
    generate_benchmark_ratios "$ratio_summary" "$ratio_output" 1 1 1 0 ||
        fail "ratio self-test could not generate c-fma+c-o3 report"
    awk -F '\t' '
        NR == 1 && ($9 != "clang_o3_ir" || $10 != "typelisp_over_clang_o3_x" || NF != 10) { exit 1 }
        $1 == "demo" && $9 == 10 && $10 == "10.000000" && NF == 10 { found = 1 }
        END { exit found ? 0 : 1 }
    ' "$ratio_output" || fail "ratio self-test c-o3 values"
    printf 'benchmark/c-o3-v3\tdemo\t5\t5\t5\t2\t1\n' >> "$ratio_summary"
    generate_benchmark_ratios "$ratio_summary" "$ratio_output" 1 1 1 1 ||
        fail "ratio self-test could not generate c-fma+c-o3+c-o3-v3 report"
    awk -F '\t' '
        NR == 1 && ($11 != "clang_o3_v3_ir" || $12 != "typelisp_over_clang_o3_v3_x" || NF != 12) { exit 1 }
        $1 == "demo" && $11 == 5 && $12 == "20.000000" && NF == 12 { found = 1 }
        END { exit found ? 0 : 1 }
    ' "$ratio_output" || fail "ratio self-test c-o3-v3 values"
    grep -v '^benchmark/c-fma' "$ratio_summary" > "$ratio_output.no-fma"
    generate_benchmark_ratios "$ratio_output.no-fma" "$ratio_output" 1 0 1 1 ||
        fail "ratio self-test could not generate c-o3+c-o3-v3 report without c-fma"
    awk -F '\t' '
        NR == 1 && ($7 != "clang_o3_ir" || $9 != "clang_o3_v3_ir" || NF != 10) { exit 1 }
        $1 == "demo" && $7 == 10 && $8 == "10.000000" && $9 == 5 && $10 == "20.000000" && NF == 10 { found = 1 }
        END { exit found ? 0 : 1 }
    ' "$ratio_output" || fail "ratio self-test c-o3+c-o3-v3 values"
    echo "[ir-count] benchmark ratio self-test passed"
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
    status_and_stderr_match \
        0 "$observable_dir/left.stderr" \
        0 "$observable_dir/right.stderr" ||
        fail "observable-output self-test rejected matching status/stderr for c-fma"
    printf 'same output\n' > "$observable_dir/right.stdout"
    if observable_outputs_match \
        0 "$observable_dir/left.stdout" "$observable_dir/left.stderr" \
        1 "$observable_dir/right.stdout" "$observable_dir/right.stderr"; then
        fail "observable-output self-test accepted different exit status"
    fi
    if status_and_stderr_match \
        0 "$observable_dir/left.stderr" \
        1 "$observable_dir/right.stderr"; then
        fail "observable-output self-test accepted different exit status for c-fma"
    fi
    printf 'unexpected diagnostic\n' > "$observable_dir/right.stderr"
    if observable_outputs_match \
        0 "$observable_dir/left.stdout" "$observable_dir/left.stderr" \
        0 "$observable_dir/right.stdout" "$observable_dir/right.stderr"; then
        fail "observable-output self-test accepted different stderr"
    fi
    if status_and_stderr_match \
        0 "$observable_dir/left.stderr" \
        0 "$observable_dir/right.stderr"; then
        fail "observable-output self-test accepted different stderr for c-fma"
    fi
    echo "[ir-count] observable-output self-test passed"
}

run_self_compile_overlay_self_test() {
    # Model the older checkout used by self-compile.sh fallback: its ordinary
    # helpers exist, but the benchmark-only library and tools do not. Reaching
    # the compiler check proves that the overlaid procedure can initialize.
    _sco_root="$ROOT/$WORKDIR/self-compile-overlay"
    case "$WORKDIR" in /*) _sco_root="$WORKDIR/self-compile-overlay" ;; esac
    mkdir -p "$_sco_root/scripts" "$_sco_root/bin"
    for _sco_file in measure-instruction-counts.sh lib-benchmark.sh lib-gate.sh lib-native-link.sh lib-linux-entry.sh; do
        cp "$ROOT/scripts/$_sco_file" "$_sco_root/scripts/$_sco_file"
    done
    # realpath is shared scratch-path validation, independent of C provenance.
    for _sco_tool in setarch awk tr sed basename dirname cmp realpath uname as ld; do
        ln -s "$(command -v "$_sco_tool")" "$_sco_root/bin/$_sco_tool"
    done
    if PATH="$_sco_root/bin" /bin/sh "$_sco_root/scripts/measure-instruction-counts.sh" \
        --self-compile-only "$_sco_root/no-compiler" > "$_sco_root/probe.log" 2>&1; then
        fail "self_compile overlay self-test unexpectedly accepted a missing compiler"
    fi
    if ! grep -F 'typelisp compiler is not executable:' "$_sco_root/probe.log" >/dev/null; then
        cat "$_sco_root/probe.log" >&2
        fail "self_compile overlay self-test did not reach the compiler check without C provenance"
    fi
    echo "[ir-count] self_compile overlay self-test passed without Valgrind or C provenance library/tools"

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
    mkdir -p "$_srv_root/scripts" "$_srv_root/bin" "$_srv_root/benchmarks" \
        "$_srv_root/perf/benchmarks"
    for _srv_script_name in measure-instruction-counts.sh lib-gate.sh \
        lib-benchmark.sh lib-benchmark-cycles.sh lib-native-link.sh \
        lib-linux-entry.sh lib-c-provenance.sh; do
        cp "$ROOT/scripts/$_srv_script_name" "$_srv_root/scripts/$_srv_script_name"
    done
    printf '/* fixture measured-region wrapper */\n' > "$_srv_root/benchmarks/cachegrind-region.c"
    for _srv_case in x x_extra y foo.bar; do
        mkdir -p "$_srv_root/benchmarks/$_srv_case"
        printf 'fn main() {}\n' > "$_srv_root/benchmarks/$_srv_case/bench.tl"
        printf 'int main(void) { return 0; }\n' > "$_srv_root/benchmarks/$_srv_case/baseline.c"
    done
    mkdir -p "$_srv_root/benchmarks/x_nobase"
    printf 'fn main() {}\n' > "$_srv_root/benchmarks/x_nobase/bench.tl"
    printf 'suites\tinstruction-main,realistic-kernel\nbenchmark/c-scalar/x\t10\n' > "$_srv_root/perf/benchmarks/x.tsv"
    printf 'suites\tinstruction-main\nbenchmark/c-scalar/x_extra\t10\n' > "$_srv_root/perf/benchmarks/x_extra.tsv"
    printf 'suites\tinstruction-main\nbenchmark/c-scalar/y\t10\n' > "$_srv_root/perf/benchmarks/y.tsv"
    printf 'suites\tinstruction-main\nbenchmark/c-scalar/foo.bar\t10\n' > "$_srv_root/perf/benchmarks/foo.bar.tsv"

    cat > "$_srv_root/bin/compiler" <<'EOF'
#!/bin/sh
printf '%s\n' "$*" >> "${STUB_COMPILER_LOG:?}"
out=
while [ "$#" -gt 0 ]; do
    if [ "$1" = "-o" ] && [ "$#" -ge 2 ]; then out=$2; shift 2; else shift; fi
done
[ -n "$out" ] || exit 1
printf '#!/bin/sh\nexit 0\n' > "$out"
chmod +x "$out"
EOF
    cat > "$_srv_root/bin/clang" <<'EOF'
#!/bin/sh
case "${1:-}" in
    --version) echo "stub clang version 1"; exit 0 ;;
    -dumpmachine) echo "x86_64-stub"; exit 0 ;;
esac
out=
while [ "$#" -gt 0 ]; do
    if [ "$1" = "-o" ] && [ "$#" -ge 2 ]; then out=$2; shift 2; else shift; fi
done
[ -n "$out" ] || exit 1
printf '#!/bin/sh\nexit 0\n' > "$out"
chmod +x "$out"
EOF
    cat > "$_srv_root/bin/valgrind" <<'EOF'
#!/bin/sh
if [ "${1:-}" = "--version" ]; then echo "valgrind stub 1"; exit 0; fi
out=
for arg in "$@"; do
    case "$arg" in --cachegrind-out-file=*) out=${arg#--cachegrind-out-file=} ;; esac
done
[ -n "$out" ] || exit 1
printf 'events: Ir\nsummary: 100\n' > "$out"
exit 0
EOF
    cat > "$_srv_root/bin/ldd" <<'EOF'
#!/bin/sh
exit 0
EOF
    chmod +x "$_srv_root/bin/compiler" "$_srv_root/bin/clang" \
        "$_srv_root/bin/valgrind" "$_srv_root/bin/ldd"

    _srv_script="$_srv_root/scripts/measure-instruction-counts.sh"
    _srv_out="$_srv_root/target/selector-out"
    _srv_log="$_srv_root/compiler.log"
    _srv_invoke() {
        _si_outfile=$1
        shift
        set +e
        env -u TYPELISP_IR_CASES -u TYPELISP_IR_FILTER -u TYPELISP_IR_OUT \
            -u TYPELISP_BIN -u TYPELISP_IR_MEASURE_C_SCALAR \
            TYPELISP_IR_SELF_STAGE2=0 STUB_COMPILER_LOG="$_srv_log" \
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
    measure_repeated self_compile "compile_cli_opt$OPT_LEVEL" 1 sde \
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

run_c_o3_self_test() {
    _o3t_root="$ROOT/$WORKDIR/c-o3-fixture"
    case "$WORKDIR" in /*) _o3t_root="$WORKDIR/c-o3-fixture" ;; esac
    rm -rf -- "$_o3t_root"
    mkdir -p "$_o3t_root/scripts" "$_o3t_root/bin" "$_o3t_root/benchmarks/x" \
        "$_o3t_root/perf/benchmarks"
    for _o3t_name in measure-instruction-counts.sh lib-gate.sh \
        lib-benchmark.sh lib-benchmark-cycles.sh lib-native-link.sh \
        lib-linux-entry.sh lib-c-provenance.sh; do
        cp "$ROOT/scripts/$_o3t_name" "$_o3t_root/scripts/$_o3t_name"
    done
    printf '/* fixture measured-region wrapper */\n' > "$_o3t_root/benchmarks/cachegrind-region.c"
    printf 'fn main() {}\n' > "$_o3t_root/benchmarks/x/bench.tl"
    printf 'int main(void) { return 0; }\n' > "$_o3t_root/benchmarks/x/baseline.c"
    printf 'suites\tinstruction-main,realistic-kernel\nbenchmark/c-scalar/x\t10\n' > "$_o3t_root/perf/benchmarks/x.tsv"

    cat > "$_o3t_root/bin/compiler" <<'EOF'
#!/bin/sh
out=
while [ "$#" -gt 0 ]; do
    if [ "$1" = "-o" ] && [ "$#" -ge 2 ]; then out=$2; shift 2; else shift; fi
done
[ -n "$out" ] || exit 1
printf '#!/bin/sh\necho ok\nexit 0\n' > "$out"
chmod +x "$out"
EOF
    cat > "$_o3t_root/bin/clang" <<'EOF'
#!/bin/sh
case "${1:-}" in
    --version) echo "stub clang version 1"; exit 0 ;;
    -dumpmachine) echo "x86_64-stub"; exit 0 ;;
esac
printf '%s\n' "$*" >> "${STUB_CLANG_LOG:?}"
is_o3=0
is_v3=0
out=
while [ "$#" -gt 0 ]; do
    case "$1" in
        -O3) is_o3=1; shift ;;
        -march=x86-64-v3) is_v3=1; shift ;;
        -o) out=$2; shift 2 ;;
        *) shift ;;
    esac
done
[ -n "$out" ] || exit 1
if [ "$is_o3" -eq 1 ] && [ "${STUB_O3_BAD_STDOUT:-0}" = "1" ]; then
    printf '#!/bin/sh\necho bad-o3\nexit 0\n' > "$out"
elif [ "$is_v3" -eq 1 ] && [ "${STUB_V3_BAD_STDERR:-0}" = "1" ]; then
    printf '#!/bin/sh\necho ok\necho bad-v3 >&2\nexit 0\n' > "$out"
else
    printf '#!/bin/sh\necho ok\nexit 0\n' > "$out"
fi
chmod +x "$out"
EOF
    cat > "$_o3t_root/bin/valgrind" <<'EOF'
#!/bin/sh
if [ "${1:-}" = "--version" ]; then echo "valgrind stub 1"; exit 0; fi
out=
bin=
while [ "$#" -gt 0 ]; do
    case "$1" in
        --cachegrind-out-file=*) out=${1#--cachegrind-out-file=}; shift ;;
        --*) shift ;;
        *) bin=$1; shift; break ;;
    esac
done
[ -n "$out" ] && [ -n "$bin" ] || exit 1
"$bin" "$@"
st=$?
case "$bin" in
    *.typelisp) ir=100 ;;
    *.c) ir=50 ;;
    *.c-scalar) ir=80 ;;
    *.c-o3) ir=25 ;;
    *.c-o3-v3) ir=20 ;;
    *) ir=100 ;;
esac
printf 'events: Ir\nsummary: %s\n' "$ir" > "$out"
exit "$st"
EOF
    cat > "$_o3t_root/bin/ldd" <<'EOF'
#!/bin/sh
exit 0
EOF
    chmod +x "$_o3t_root/bin/compiler" "$_o3t_root/bin/clang" \
        "$_o3t_root/bin/valgrind" "$_o3t_root/bin/ldd"

    _o3t_clang_log="$_o3t_root/clang.log"
    _o3t_out="$_o3t_root/target/o3-out"
    : > "$_o3t_clang_log"
    env -u TYPELISP_IR_CASES -u TYPELISP_IR_FILTER -u TYPELISP_IR_OUT \
        -u TYPELISP_BIN -u TYPELISP_IR_MEASURE_C_SCALAR \
        TYPELISP_IR_SELF_STAGE2=0 STUB_CLANG_LOG="$_o3t_clang_log" \
        PATH="$_o3t_root/bin:$PATH" \
        /bin/sh "$_o3t_root/scripts/measure-instruction-counts.sh" \
        --benchmarks-only --runs 2 --cases x --c-scalar --c-o3 --c-o3-v3 \
        --output "$_o3t_out" "$_o3t_root/bin/compiler" > "$_o3t_root/ok.log" 2>&1 || {
        cat "$_o3t_root/ok.log" >&2
        fail "c-o3 self-test: valid --c-o3 --c-o3-v3 run failed"
    }
    grep -Fq -- '-O3 -march=x86-64 -ffp-contract=off ' "$_o3t_clang_log" ||
        fail "c-o3 self-test: clang did not receive -O3 -march=x86-64 -ffp-contract=off"
    grep -Fq -- '-O3 -march=x86-64-v3 -ffp-contract=off ' "$_o3t_clang_log" ||
        fail "c-o3 self-test: clang did not receive -O3 -march=x86-64-v3 -ffp-contract=off"
    awk -F '\t' '$1 == "benchmark/c-o3" && $2 == "x" { n++ } END { exit n == 2 ? 0 : 1 }' \
        "$_o3t_out/runs.tsv" || fail "c-o3 self-test: missing raw c-o3 rows in runs.tsv"
    awk -F '\t' '$1 == "benchmark/c-o3-v3" && $2 == "x" { n++ } END { exit n == 2 ? 0 : 1 }' \
        "$_o3t_out/runs.tsv" || fail "c-o3 self-test: missing raw c-o3-v3 rows in runs.tsv"
    awk -F '\t' '
        NR == 1 && $7 == "clang_o3_ir" && $8 == "typelisp_over_clang_o3_x" &&
            $9 == "clang_o3_v3_ir" && $10 == "typelisp_over_clang_o3_v3_x" { hdr = 1 }
        $1 == "x" && $7 == 25 && $8 == "4.000000" && $9 == 20 && $10 == "5.000000" { row = 1 }
        END { exit (hdr && row) ? 0 : 1 }
    ' "$_o3t_out/ratios.tsv" || fail "c-o3 self-test: unexpected ratios.tsv"
    jq -e '(.rows | keys | map(select(startswith("benchmark/c-o3"))) | length) == 0' \
        "$_o3t_out/c-provenance.json" >/dev/null ||
        fail "c-o3 self-test: c-provenance.json must exclude c-o3 and c-o3-v3"

    # Negative controls: stdout mismatch on c-o3 and stderr mismatch on c-o3-v3 MUST fail.
    : > "$_o3t_clang_log"
    rm -rf -- "$_o3t_out"
    if env -u TYPELISP_IR_CASES -u TYPELISP_IR_FILTER -u TYPELISP_IR_OUT \
        -u TYPELISP_BIN -u TYPELISP_IR_MEASURE_C_SCALAR \
        TYPELISP_IR_SELF_STAGE2=0 STUB_CLANG_LOG="$_o3t_clang_log" \
        STUB_O3_BAD_STDOUT=1 PATH="$_o3t_root/bin:$PATH" \
        /bin/sh "$_o3t_root/scripts/measure-instruction-counts.sh" \
        --benchmarks-only --runs 1 --cases x --c-o3 \
        --output "$_o3t_out" "$_o3t_root/bin/compiler" > "$_o3t_root/bad-o3.log" 2>&1; then
        cat "$_o3t_root/bad-o3.log" >&2
        fail "c-o3 self-test: accepted stdout mismatch for --c-o3"
    fi
    grep -Fq 'observable output differs: benchmark x TypeLisp vs -O3 C' "$_o3t_root/bad-o3.log" || {
        cat "$_o3t_root/bad-o3.log" >&2
        fail "c-o3 self-test: missing stdout mismatch diagnostic for --c-o3"
    }

    : > "$_o3t_clang_log"
    rm -rf -- "$_o3t_out"
    if env -u TYPELISP_IR_CASES -u TYPELISP_IR_FILTER -u TYPELISP_IR_OUT \
        -u TYPELISP_BIN -u TYPELISP_IR_MEASURE_C_SCALAR \
        TYPELISP_IR_SELF_STAGE2=0 STUB_CLANG_LOG="$_o3t_clang_log" \
        STUB_V3_BAD_STDERR=1 PATH="$_o3t_root/bin:$PATH" \
        /bin/sh "$_o3t_root/scripts/measure-instruction-counts.sh" \
        --benchmarks-only --runs 1 --cases x --c-o3-v3 \
        --output "$_o3t_out" "$_o3t_root/bin/compiler" > "$_o3t_root/bad-v3.log" 2>&1; then
        cat "$_o3t_root/bad-v3.log" >&2
        fail "c-o3 self-test: accepted stderr mismatch for --c-o3-v3"
    fi
    grep -Fq 'observable output differs: benchmark x TypeLisp vs -O3 x86-64-v3 C' "$_o3t_root/bad-v3.log" || {
        cat "$_o3t_root/bad-v3.log" >&2
        fail "c-o3 self-test: missing stderr mismatch diagnostic for --c-o3-v3"
    }
    echo "[ir-count] c-o3/c-o3-v3 self-test passed"
}

if [ "$SELF_TEST" -eq 1 ]; then
    run_c_region_self_test
    run_observable_output_self_test
    run_ratio_self_test
    run_self_compile_overlay_self_test
    run_selector_validation_self_test
    run_c_o3_self_test
    exit 0
fi

echo "[ir-count] compiler: $COMPILER"
if [ "$MEASURE_BENCHMARKS" -eq 1 ]; then
    echo "[ir-count] TypeLisp benchmark opt-level: $BENCH_OPT_LEVEL"
    echo "[ir-count] C benchmark compiler: clang $C_OPT"
    echo "[ir-count] C benchmark region: Cachegrind starts at C main"
    if [ "$C_SCALAR" -eq 1 ]; then
        echo "[ir-count] scalar C baseline: clang $C_OPT -fno-vectorize -fno-slp-vectorize"
    fi
    if [ "$C_FMA" -eq 1 ]; then
        echo "[ir-count] AVX2+FMA C baseline: clang $C_OPT -mavx2 -mfma -mno-avx512f -ffp-contract=fast (informational)"
    fi
    if [ "$C_O3" -eq 1 ]; then
        echo "[ir-count] -O3 C baseline: clang -O3 -march=x86-64 -ffp-contract=off (local-only, informational)"
    fi
    if [ "$C_O3_V3" -eq 1 ]; then
        echo "[ir-count] -O3 x86-64-v3 C baseline: clang -O3 -march=x86-64-v3 -ffp-contract=off (local-only, informational)"
    fi
fi
echo "[ir-count] output: $WORKDIR"
echo "[ir-count] runs per case: $RUNS"
if [ -n "$CASES" ]; then
    echo "[ir-count] exact benchmark cases: $CASES"
fi

if [ "$MEASURE_BENCHMARKS" -eq 1 ]; then
    REALISTIC_KERNEL_CASES=$(benchmark_ci_case_csv "$ROOT" realistic-kernel) || exit 1
    if [ "$CYCLES" -eq 1 ]; then
        BENCH_CYCLES_PIN_CPU=$CPU
        bench_cycles_init
    fi
    c_provenance_init
    measure_benchmarks
    generate_benchmark_ratios "$SUMMARY_TSV" "$RATIOS_TSV" "$C_SCALAR" "$C_FMA" "$C_O3" "$C_O3_V3" ||
        fail "could not generate benchmark ratio report"
    c_provenance_complete
    echo "[ir-count] C comparison provenance: $C_PROVENANCE"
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
if [ "$MEASURE_BENCHMARKS" -eq 1 ]; then
    echo "[ir-count] ratios: $RATIOS_TSV"
    cat "$RATIOS_TSV"
    report_realistic_kernel_ir
    if [ "$CYCLES" -eq 1 ]; then
        echo "[ir-count] cycle ratios and realistic-kernel cycle geomeans"
        bench_cycles_report "$REALISTIC_KERNEL_CASES"
    fi
fi
