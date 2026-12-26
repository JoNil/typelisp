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

if [ "$MEASURE_BENCHMARKS" -eq 0 ] && [ "$MEASURE_SELF_COMPILE" -eq 0 ]; then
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
if [ "$MEASURE_BENCHMARKS" -eq 1 ]; then tools="valgrind clang $tools"; fi
if [ "$COMPILER_CACHE_MISSES" -eq 1 ]; then tools="valgrind $tools"; fi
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
bench_compiler "$SEED_ARG"
if [ -z "$SEED_ARG" ] && [ -z "${TYPELISP_BIN:-}" ] && [ "$SELF_STAGE2" = 1 ]; then
    BUILD_STAGE2_FROM_SEED=1
fi

if [ "$MEASURE_SELF_COMPILE" -eq 1 ] &&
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
