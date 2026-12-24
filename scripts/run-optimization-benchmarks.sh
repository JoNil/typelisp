#!/usr/bin/env sh
set -eu

# run-optimization-benchmarks.sh - optimizer corpus stdout comparison.
#
# The harness compares paired TypeLisp and C programs from every top-level
# benchmarks/*/ directory that carries optimization.tsv metadata: it builds and
# runs each selected pair once and compares stdout. Linux CI passes positive
# suite membership from perf/benchmarks/*.tsv.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

CLANG_OPT=${TYPELISP_BENCH_CLANG_OPT:--O3}
FILTER=
CASES=
TL_CORRECTNESS_OPT_LEVEL=${TYPELISP_BENCH_TL_OPT_LEVEL:-}

usage() {
    cat <<'EOF'
usage: scripts/run-optimization-benchmarks.sh [options]

Options:
  --filter NAME    Run cases whose current or legacy names match/start with NAME
  --cases A,B,...  Run an exact comma-separated case list
  --clang-opt OPT  clang optimization flag (default: TYPELISP_BENCH_CLANG_OPT or -O3)
  --tl-opt-level N  Compile TypeLisp cases with --opt-level N
  -h, --help       Show this help

TYPELISP_OPT_BENCH_CORRECTNESS_WORKERS controls correctness concurrency (default 4, range 1-8).
EOF
}

while [ "$#" -gt 0 ]; do
    case "$1" in
        --filter)
            [ "$#" -ge 2 ] || {
                echo "missing value for --filter" >&2
                exit 1
            }
            FILTER=$2
            shift 2
            ;;
        --cases)
            [ "$#" -ge 2 ] || {
                echo "missing value for --cases" >&2
                exit 1
            }
            CASES=$2
            shift 2
            ;;
        --clang-opt)
            [ "$#" -ge 2 ] || {
                echo "missing value for --clang-opt" >&2
                exit 1
            }
            CLANG_OPT=$2
            shift 2
            ;;
        --tl-opt-level)
            [ "$#" -ge 2 ] || {
                echo "missing value for --tl-opt-level" >&2
                exit 1
            }
            TL_CORRECTNESS_OPT_LEVEL=$2
            shift 2
            ;;
        -h | --help)
            usage
            exit 0
            ;;
        *)
            echo "unknown option: $1" >&2
            usage >&2
            exit 1
            ;;
    esac
done

case "$CLANG_OPT" in
    -O0 | -O1 | -O2 | -O3 | -Os | -Oz | -Og) ;;
    *)
        echo "--clang-opt must be a single clang optimization flag: $CLANG_OPT" >&2
        exit 1
        ;;
esac

case "$TL_CORRECTNESS_OPT_LEVEL" in
    "" | 0 | 1 | 2) ;;
    *)
        echo "--tl-opt-level must be 0, 1, or 2: $TL_CORRECTNESS_OPT_LEVEL" >&2
        exit 1
        ;;
esac

HOST_OS=linux
EXE=
TARGET_ARGS=
TL_COMPILE_TARGET_ARGS=
case "$(uname -s)" in
    Linux*) HOST_OS=linux ;;
    MINGW* | MSYS* | CYGWIN*)
        HOST_OS=windows
        EXE=.exe
        TARGET_ARGS="--target windows-x86_64"
        TL_COMPILE_TARGET_ARGS="--target windows-x86_64 --cfg windows"
        ;;
    *)
        echo "optimization benchmark harness is unsupported on this host: $(uname -s)" >&2
        exit 1
        ;;
esac

[ -z "$FILTER" ] || [ -z "$CASES" ] || {
    echo "--filter and --cases are mutually exclusive" >&2
    exit 1
}

GATE_FAIL_PREFIX='FAIL: '
. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-benchmark.sh"
. "$ROOT/scripts/lib-correctness-pool.sh"
CORRECTNESS_WORKERS=${TYPELISP_OPT_BENCH_CORRECTNESS_WORKERS-4}
correctness_pool_validate_workers TYPELISP_OPT_BENCH_CORRECTNESS_WORKERS "$CORRECTNESS_WORKERS"
gate_compiler
gate_require_compiler

_tools="clang awk tr"
if [ "$HOST_OS" = linux ]; then
    _tools="$_tools as ld"
fi
for _tool in $_tools; do
    command -v "$_tool" >/dev/null 2>&1 || {
        echo "missing tool: $_tool" >&2
        exit 1
    }
done
if [ "$HOST_OS" = windows ]; then
    command -v lld-link >/dev/null 2>&1 || command -v lld-link.exe >/dev/null 2>&1 || {
        echo "missing tool: lld-link" >&2
        exit 1
    }
fi

. "$ROOT/scripts/lib-native-link.sh"
native_link_detect_host
configure_toolchain

# Each --tl-opt-level runs as its own gate, so it keeps its own directory.
WORKDIR="$ROOT/target/optimization-bench${TL_CORRECTNESS_OPT_LEVEL:+-opt$TL_CORRECTNESS_OPT_LEVEL}"
rm -rf "$WORKDIR"
mkdir -p "$WORKDIR"

REQUESTED_CASES="$WORKDIR/requested-cases.txt"
MATCHED_CASES="$WORKDIR/matched-cases.txt"
: > "$REQUESTED_CASES"
: > "$MATCHED_CASES"
if [ -n "$CASES" ]; then
    case "$CASES" in
        ,*|*,|*,,*)
            echo "--cases contains an empty case: $CASES" >&2
            exit 1
            ;;
    esac
    printf '%s\n' "$CASES" | tr ',' '\n' > "$REQUESTED_CASES"
    _duplicate=$(awk 'seen[$0]++ { print; exit }' "$REQUESTED_CASES")
    [ -z "$_duplicate" ] || {
        echo "duplicate case in --cases: $_duplicate" >&2
        exit 1
    }
    while IFS= read -r _requested; do
        case "$_requested" in
            "" | *[!A-Za-z0-9_.-]*)
                echo "invalid case in --cases: $_requested" >&2
                exit 1
                ;;
        esac
    done < "$REQUESTED_CASES"
fi

read_optimization_metadata() {
    bench_metadata "$1"
    CASE_CATEGORY=$BENCH_CATEGORY
    CASE_ARGS=$BENCH_ARGS
    case "$CASE_CATEGORY" in
        "" | *[!A-Za-z0-9_-]*)
            fail "invalid category for $2: $CASE_CATEGORY"
            ;;
    esac
    [ -n "$CASE_ARGS" ] || fail "missing args for $2"
}

case_matches_filter() {
    _name=$1
    _legacy_name=$2
    _filter=$3

    [ -n "$_filter" ] || return 0
    case "$_name" in
        "$_filter" | "$_filter"*) return 0 ;;
    esac
    case "$_legacy_name" in
        "$_filter" | "$_filter"*) return 0 ;;
    esac
    return 1
}

run_capture_once() {
    _bin=$1
    _stdout=$2
    _stderr=$3
    shift 3

    set +e
    "$_bin" "$@" > "$_stdout" 2> "$_stderr"
    _status=$?
    set -e

    if [ "$_status" -ne 0 ]; then
        echo "FAIL: $_bin exited $_status" >&2
        if [ -s "$_stdout" ]; then sed 's/^/  stdout: /' "$_stdout" >&2; fi
        if [ -s "$_stderr" ]; then sed 's/^/  stderr: /' "$_stderr" >&2; fi
        exit 1
    fi
    if [ -s "$_stderr" ]; then
        echo "FAIL: $_bin wrote stderr" >&2
        sed 's/^/  stderr: /' "$_stderr" >&2
        exit 1
    fi
}

normalize_stdout_for_compare() {
    _src=$1
    _out=$2
    # Windows C stdio writes CRLF in text mode; TypeLisp writes LF.
    tr -d '\r' < "$_src" > "$_out"
}

compile_tl_correctness() {
    _src=$1
    _asm=$2
    _obj=$3
    _bin=$4
    _out=$5
    _err=$6

    set +e
    if [ -n "$TL_CORRECTNESS_OPT_LEVEL" ]; then
        # shellcheck disable=SC2086
        "$COMPILER" compile "$_src" --stdlib-root "$ROOT/stdlib" -o "$_asm" $TL_COMPILE_TARGET_ARGS --opt-level "$TL_CORRECTNESS_OPT_LEVEL" > "$_out" 2> "$_err"
    else
        # shellcheck disable=SC2086
        "$COMPILER" compile "$_src" --stdlib-root "$ROOT/stdlib" -o "$_asm" $TL_COMPILE_TARGET_ARGS > "$_out" 2> "$_err"
    fi
    _status=$?
    set -e

    if [ "$_status" -ne 0 ]; then
        echo "FAIL: typelisp compile exited $_status for $_src" >&2
        if [ -s "$_out" ]; then sed 's/^/  stdout: /' "$_out" >&2; fi
        if [ -s "$_err" ]; then sed 's/^/  stderr: /' "$_err" >&2; fi
        exit 1
    fi
    if [ -s "$_err" ]; then
        echo "FAIL: typelisp compile wrote stderr for $_src" >&2
        sed 's/^/  stderr: /' "$_err" >&2
        exit 1
    fi
    if ! assemble_and_link "$COMPILER" "$_src" "$_asm" "$_obj" "$_bin" >> "$_out" 2>> "$_err"; then
        echo "FAIL: typelisp assemble/link failed for $_src" >&2
        if [ -s "$_out" ]; then sed 's/^/  stdout: /' "$_out" >&2; fi
        if [ -s "$_err" ]; then sed 's/^/  stderr: /' "$_err" >&2; fi
        exit 1
    fi
}

build_c_correctness() {
    _src=$1
    _bin=$2
    _out=$3
    _err=$4

    set +e
    clang "$CLANG_OPT" -std=c11 -DNDEBUG "$_src" -o "$_bin" > "$_out" 2> "$_err"
    _status=$?
    set -e

    if [ "$_status" -ne 0 ]; then
        echo "FAIL: clang exited $_status for $_src" >&2
        if [ -s "$_out" ]; then sed 's/^/  stdout: /' "$_out" >&2; fi
        if [ -s "$_err" ]; then sed 's/^/  stderr: /' "$_err" >&2; fi
        exit 1
    fi
    if [ -s "$_err" ]; then
        echo "FAIL: clang wrote stderr for $_src" >&2
        sed 's/^/  stderr: /' "$_err" >&2
        exit 1
    fi
}

correctness_pool_job() {
    _name=${1#case-}
    _case_dir="$ROOT/benchmarks/$_name"
    read_optimization_metadata "$_case_dir/optimization.tsv" "$_name"
    _args=$CASE_ARGS

    _tl_src="$_case_dir/bench.tl"
    _c_src="$_case_dir/baseline.c"
    [ -f "$_tl_src" ] || fail "missing TypeLisp benchmark: $_tl_src"
    [ -f "$_c_src" ] || fail "missing C benchmark: $_c_src"

    _tl_asm="$WORKDIR/$_name.tl.s"
    _tl_obj="$WORKDIR/$_name.tl.o"
    _tl_bin="$WORKDIR/$_name.tl$EXE"
    _c_bin="$WORKDIR/$_name.c$EXE"

    compile_tl_correctness "$_tl_src" "$_tl_asm" "$_tl_obj" "$_tl_bin" "$WORKDIR/$_name.tl.build.stdout" "$WORKDIR/$_name.tl.build.stderr"
    build_c_correctness "$_c_src" "$_c_bin" "$WORKDIR/$_name.c.build.stdout" "$WORKDIR/$_name.c.build.stderr"

    # Manifest args are intentionally simple space-separated benchmark knobs.
    # shellcheck disable=SC2086
    run_capture_once "$_tl_bin" "$WORKDIR/$_name.tl.once.stdout" "$WORKDIR/$_name.tl.once.stderr" $_args
    # shellcheck disable=SC2086
    run_capture_once "$_c_bin" "$WORKDIR/$_name.c.once.stdout" "$WORKDIR/$_name.c.once.stderr" $_args
    normalize_stdout_for_compare "$WORKDIR/$_name.tl.once.stdout" "$WORKDIR/$_name.tl.once.norm.stdout"
    normalize_stdout_for_compare "$WORKDIR/$_name.c.once.stdout" "$WORKDIR/$_name.c.once.norm.stdout"
    if ! cmp -s "$WORKDIR/$_name.tl.once.norm.stdout" "$WORKDIR/$_name.c.once.norm.stdout"; then
        echo "FAIL: output mismatch for $_name" >&2
        if command -v diff >/dev/null 2>&1; then
            diff -u "$WORKDIR/$_name.c.once.norm.stdout" "$WORKDIR/$_name.tl.once.norm.stdout" >&2 || true
        fi
        if command -v sha256sum >/dev/null 2>&1; then
            sha256sum "$_tl_asm" "$_c_bin" "$_tl_bin" >&2 || true
        fi
        if command -v awk >/dev/null 2>&1; then
            echo "TypeLisp generated assembly for $_name:" >&2
            awk -v label="_tl_${_name}_" '
                index($0, label) == 1 { show = 1; count = 0 }
                show && count < 220 { print; count++ }
                show && /^([[:space:]]*\.seh_endproc|\.L_tl_seh_end_[0-9]+:)/ { show = 0 }
                show && /^[[:space:]]*\.size/ { show = 0 }
            ' "$_tl_asm" >&2 || true
        fi
        _objdump=
        if command -v llvm-objdump >/dev/null 2>&1; then
            _objdump=llvm-objdump
        elif command -v objdump >/dev/null 2>&1; then
            _objdump=objdump
        fi
        if [ -n "$_objdump" ] && command -v awk >/dev/null 2>&1; then
            echo "TypeLisp linked disassembly near remainder for $_name:" >&2
            "$_objdump" -d "$_tl_bin" | awk '
                {
                    ring[NR % 32] = $0
                    lower = tolower($0)
                    if (index(lower, "3b9aca07") || index($0, "1000000007")) {
                        start = NR - 24
                        for (i = start; i < NR; i++) {
                            if (i > 0 && ((i % 32) in ring)) print ring[i % 32]
                        }
                        print
                        after = 48
                        next
                    }
                    if (after > 0) {
                        print
                        after--
                    }
                }
            ' >&2 || true
        fi
        exit 1
    fi
    printf 'correctness OK: %s\n' "$_name"
}

printf 'optimization correctness harness (host=%s, clang %s)\n' "$HOST_OS" "$CLANG_OPT"
printf 'compiler: %s\n\n' "$COMPILER"
if [ -n "$TL_CORRECTNESS_OPT_LEVEL" ]; then
    printf 'typelisp opt-level: %s\n\n' "$TL_CORRECTNESS_OPT_LEVEL"
fi

matched=0
for _metadata in "$ROOT"/benchmarks/*/optimization.tsv; do
    [ -e "$_metadata" ] || continue
    _case_dir=$(dirname "$_metadata")
    _name=$(basename "$_case_dir")
    _legacy_name=$_name
    case "$_legacy_name" in
        opt_*) _legacy_name=${_legacy_name#opt_} ;;
    esac
    case "$_name" in
        "" | *[!A-Za-z0-9_]*)
            fail "invalid case name: $_name"
            ;;
    esac
    if [ -n "$CASES" ]; then
        grep -Fqx "$_name" "$REQUESTED_CASES" || continue
    else
        case_matches_filter "$_name" "$_legacy_name" "$FILTER" || continue
    fi
    printf '%s\n' "$_name" >> "$MATCHED_CASES"
    matched=$((matched + 1))
done

if [ "$matched" -eq 0 ]; then
    fail "no benchmark cases matched (filter='$FILTER', cases='$CASES')"
fi

correctness_pool_cases "$WORKDIR" "$CORRECTNESS_WORKERS" "$MATCHED_CASES"

if [ -n "$CASES" ]; then
    while IFS= read -r _requested; do
        grep -Fqx "$_requested" "$MATCHED_CASES" ||
            fail "unknown optimization benchmark case: $_requested"
    done < "$REQUESTED_CASES"
fi
