#!/usr/bin/env sh
set -eu
LC_ALL=C
export LC_ALL

# scripts/bench.sh - TypeLisp vs clang output parity.
#
# Builds each selected benchmark pair once, runs both programs once and
# compares exact stdout, stderr, and exit status. Linux CI passes the positive
# benchmark suite from perf/benchmarks/*.tsv; instruction suites validate their
# output parity while collecting cachegrind counts.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-benchmark.sh"
. "$ROOT/scripts/lib-correctness-pool.sh"

OUTDIR=${BENCH_OUT:-"$ROOT/target/bench-report"}
FILTER=${BENCH_FILTER:-}
CASES=${BENCH_CASES:-}

usage() {
    cat <<'EOF'
usage: scripts/bench.sh [OPTIONS]

  --output DIR        Build and log directory (default target/bench-report).
  --cases A,B,...     Exact ordered benchmark case list.
  --filter TEXT       Select discovered case names containing TEXT.
  --help              Show this help.

Environment mirrors: BENCH_OUT, BENCH_CASES, BENCH_FILTER, and TYPELISP_BIN.
TYPELISP_BENCH_CORRECTNESS_WORKERS controls correctness concurrency (default 4, range 1-8).
EOF
}

while [ "$#" -gt 0 ]; do
    case "$1" in
        --output)
            [ "$#" -ge 2 ] || { echo "--output requires a value" >&2; exit 2; }
            OUTDIR=$2
            shift 2
            ;;
        --cases)
            [ "$#" -ge 2 ] || { echo "--cases requires a value" >&2; exit 2; }
            CASES=$2
            shift 2
            ;;
        --filter)
            [ "$#" -ge 2 ] || { echo "--filter requires a value" >&2; exit 2; }
            FILTER=$2
            shift 2
            ;;
        --help|-h)
            usage
            exit 0
            ;;
        *)
            echo "unknown benchmark harness argument: $1" >&2
            usage >&2
            exit 2
            ;;
    esac
done

if [ -n "$CASES" ] && [ -n "$FILTER" ]; then
    echo "--cases/BENCH_CASES and --filter/BENCH_FILTER are mutually exclusive" >&2
    exit 2
fi
case "$CASES$FILTER$OUTDIR" in
    *"	"*|*"
"*)
        echo "benchmark arguments must not contain tabs or newlines" >&2
        exit 2
        ;;
esac

HOST_OS=linux
EXE=
TARGET_ARGS=
case "$(uname -s)" in
    Linux*) HOST_OS=linux ;;
    MINGW* | MSYS* | CYGWIN*)
        HOST_OS=windows
        EXE=.exe
        TARGET_ARGS="--target windows-x86_64"
        ;;
    *)
        echo "benchmark harness is unsupported on this host" >&2
        exit 1
        ;;
esac

CORRECTNESS_WORKERS=${TYPELISP_BENCH_CORRECTNESS_WORKERS-4}
correctness_pool_validate_workers TYPELISP_BENCH_CORRECTNESS_WORKERS "$CORRECTNESS_WORKERS"

bench_compiler

command -v clang >/dev/null 2>&1 || {
    echo "missing clang (C baseline compiler)" >&2
    exit 1
}
if [ "$HOST_OS" = linux ]; then
    command -v as >/dev/null 2>&1 || { echo "missing assembler: as" >&2; exit 1; }
    command -v ld >/dev/null 2>&1 || { echo "missing linker: ld" >&2; exit 1; }
fi
mkdir -p "$OUTDIR"
OUTDIR=$(CDPATH= cd -- "$OUTDIR" && pwd)
case "$OUTDIR" in
    /|"$ROOT")
        echo "unsafe benchmark output directory: $OUTDIR" >&2
        exit 1
        ;;
esac
WORKDIR="$OUTDIR/build"
LOGDIR="$OUTDIR/logs"
rm -rf "$WORKDIR" "$LOGDIR"
mkdir -p "$WORKDIR" "$LOGDIR"

CR=$(printf '\r')
normalize_output() {
    _source=$1
    _normalized=$2
    if [ "$HOST_OS" = windows ]; then
        # clang-linked Windows stdio emits CRLF while the TypeLisp runtime writes
        # LF directly. Retain the raw logs, but compare the logical text stream.
        sed "s/${CR}\$//" "$_source" >"$_normalized"
    else
        cp "$_source" "$_normalized"
    fi
}

run_build() {
    _out=$1
    shift
    "$@" >"$_out.build.stdout" 2>"$_out.build.stderr" || {
        echo "FAIL: build command failed: $*" >&2
        sed 's/^/  /' "$_out.build.stderr" >&2 || true
        exit 1
    }
}

run_status() {
    _stdout=$1
    _stderr=$2
    shift 2
    set +e
    "$@" >"$_stdout" 2>"$_stderr"
    _status=$?
    set -e
    printf '%s\n' "$_status"
}

DISCOVERED="$WORKDIR/discovered.txt"
SELECTED="$WORKDIR/selected.txt"
: >"$DISCOVERED"
for _bench_tl in benchmarks/*/bench.tl; do
    [ -e "$_bench_tl" ] || continue
    _dir=$(dirname "$_bench_tl")
    [ -f "$_dir/baseline.c" ] || continue
    _name=$(basename "$_dir")
    case "$_name" in
        *[!A-Za-z0-9_.-]*)
            echo "unsafe benchmark directory label: $_name" >&2
            exit 1
            ;;
    esac
    printf '%s\n' "$_name" >>"$DISCOVERED"
done

: >"$SELECTED"
if [ -n "$CASES" ]; then
    case "$CASES" in
        ,*|*,|*,,*)
            echo "BENCH_CASES/--cases contains an empty case: $CASES" >&2
            exit 2
            ;;
    esac
    printf '%s\n' "$CASES" | tr ',' '\n' >"$WORKDIR/requested.txt"
    _duplicates=$(sort "$WORKDIR/requested.txt" | uniq -d | tr '\n' ' ')
    [ -z "$_duplicates" ] || {
        echo "duplicate benchmark case(s): $_duplicates" >&2
        exit 2
    }
    while IFS= read -r _name; do
        case "$_name" in
            *[!A-Za-z0-9_.-]*|"")
                echo "invalid benchmark case label: $_name" >&2
                exit 2
                ;;
        esac
        grep -Fqx "$_name" "$DISCOVERED" || {
            echo "unknown comparison benchmark case: $_name" >&2
            exit 2
        }
        printf '%s\n' "$_name" >>"$SELECTED"
    done <"$WORKDIR/requested.txt"
else
    while IFS= read -r _name; do
        case "$_name" in
            *"$FILTER"*) printf '%s\n' "$_name" >>"$SELECTED" ;;
        esac
    done <"$DISCOVERED"
fi

FOUND=$(awk 'END { print NR + 0 }' "$SELECTED")
[ "$FOUND" -gt 0 ] || {
    echo "no benchmarks matched (filter='$FILTER', cases='$CASES')" >&2
    exit 1
}

correctness_pool_job() {
    name=${1#case-}
    dir="benchmarks/$name"
    bench_metadata "$dir/optimization.tsv"
    bench_args=$BENCH_ARGS
    tl_bin="$WORKDIR/$name.typelisp$EXE"
    c_bin="$WORKDIR/$name.clang_auto$EXE"
    run_build "$WORKDIR/$name.typelisp" \
        "$COMPILER" build "$dir/bench.tl" --stdlib-root "$ROOT/stdlib" -o "$tl_bin" $TARGET_ARGS
    run_build "$WORKDIR/$name.clang_auto" \
        clang -O2 "$dir/baseline.c" -o "$c_bin"

    # shellcheck disable=SC2086
    tl_status=$(run_status "$LOGDIR/$name.typelisp.stdout" \
        "$LOGDIR/$name.typelisp.stderr" "$tl_bin" $bench_args)
    # shellcheck disable=SC2086
    c_status=$(run_status "$LOGDIR/$name.clang_auto.stdout" \
        "$LOGDIR/$name.clang_auto.stderr" "$c_bin" $bench_args)
    normalize_output "$LOGDIR/$name.typelisp.stdout" \
        "$WORKDIR/$name.typelisp.stdout.normalized"
    normalize_output "$LOGDIR/$name.typelisp.stderr" \
        "$WORKDIR/$name.typelisp.stderr.normalized"
    normalize_output "$LOGDIR/$name.clang_auto.stdout" \
        "$WORKDIR/$name.clang_auto.stdout.normalized"
    normalize_output "$LOGDIR/$name.clang_auto.stderr" \
        "$WORKDIR/$name.clang_auto.stderr.normalized"
    if [ "$tl_status" != "$c_status" ] ||
       ! cmp -s "$WORKDIR/$name.typelisp.stdout.normalized" \
           "$WORKDIR/$name.clang_auto.stdout.normalized" ||
       ! cmp -s "$WORKDIR/$name.typelisp.stderr.normalized" \
           "$WORKDIR/$name.clang_auto.stderr.normalized"; then
        echo "FAIL: $name observable output differs (typelisp status $tl_status, clang status $c_status)" >&2
        exit 1
    fi
    printf 'correctness OK: %s -- exact stdout/stderr and exit %s agree\n' \
        "$name" "$tl_status"
}

echo "TypeLisp/C output parity (host=$HOST_OS)"
echo "compiler: $COMPILER"
echo
correctness_pool_cases "$WORKDIR" "$CORRECTNESS_WORKERS" "$SELECTED"
echo "benchmark correctness completed: $FOUND benchmark(s)"
