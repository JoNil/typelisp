#!/usr/bin/env sh

# lib-benchmark.sh - support shared by the benchmark harnesses: bench.sh,
# run-optimization-benchmarks.sh, measure-instruction-counts.sh,
# measure-spmd-mode-instruction-counts.sh and check-instruction-counts.sh.
# The helpers report through lib-gate.sh's `fail`; source that first.
# POSIX sh only.

# bench_compiler [PATH]
#   Set COMPILER to PATH, else TYPELISP_BIN, else the published stage0; resolve
#   it against ROOT and require it to be executable.
bench_compiler() {
    if [ -n "${1:-}" ]; then
        COMPILER=$1
    else
        gate_compiler
    fi
    gate_compiler_absolute
    gate_require_compiler
}

# bench_metadata FILE
#   Read the one `category|args` row of a benchmark's optimization.tsv into
#   BENCH_CATEGORY and BENCH_ARGS, skipping blank and `#` lines and trailing
#   CRs. A missing FILE leaves both empty.
bench_metadata() {
    BENCH_CATEGORY=
    BENCH_ARGS=
    [ -f "$1" ] || return 0
    _bm_cr=$(printf '\r')
    _bm_line=
    while IFS= read -r _bm_row || [ -n "$_bm_row" ]; do
        _bm_row=${_bm_row%"$_bm_cr"}
        case "$_bm_row" in
            "" | \#*) continue ;;
        esac
        [ -z "$_bm_line" ] || fail "multiple metadata rows in $1"
        _bm_line=$_bm_row
    done < "$1"
    [ -n "$_bm_line" ] || fail "missing metadata row in $1"
    [ "$(printf '%s\n' "$_bm_line" | awk -F'|' '{ print NF }')" -eq 2 ] ||
        fail "metadata line must have 2 fields: $1: $_bm_line"
    BENCH_CATEGORY=${_bm_line%%|*}
    BENCH_ARGS=${_bm_line#*|}
}

# bench_safe_name TEXT
#   Print TEXT with every character outside [A-Za-z0-9_.-] replaced by `_`.
bench_safe_name() {
    printf '%s' "$1" | tr -c 'A-Za-z0-9_.-' '_'
}

# benchmark_discover_bench_tl ROOT
#   Print the sorted relative paths of every ROOT/benchmarks/*/bench.tl.
benchmark_discover_bench_tl() {
    _bdbt_root=$1
    (
        cd "$_bdbt_root" || exit 1
        LC_ALL=C
        for _bdbt_file in benchmarks/*/bench.tl; do
            [ -f "$_bdbt_file" ] || continue
            printf '%s\n' "$_bdbt_file"
        done | LC_ALL=C sort
    )
}

# benchmark_discover_cases ROOT
#   Print sorted benchmark case names discovered from ROOT/benchmarks/*/bench.tl.
benchmark_discover_cases() {
    _bdc_paths=$(benchmark_discover_bench_tl "$1") || return 1
    if [ -n "$_bdc_paths" ]; then
        printf '%s\n' "$_bdc_paths" | sed 's|^benchmarks/||; s|/bench\.tl$||'
    fi
}

# benchmark_selector_validate LABEL CSV ALLOWED_CASES
#   Strictly validate CSV as comma-separated exact benchmark case names.
#   ALLOWED_CASES is a newline-separated list of known case names. Reject an
#   empty list, empty segments, characters outside [A-Za-z0-9_.-], path-like
#   or hidden names (leading dot, `..` segments), duplicates, and names
#   outside ALLOWED_CASES. Every diagnostic names its selector.
benchmark_selector_validate() {
    _bsv_label=$1
    _bsv_csv=$2
    _bsv_allowed=$3
    _bsv_failed=0
    _bsv_nl='
'
    if [ -z "$_bsv_csv" ]; then
        printf "invalid %s selector '<empty>': empty selector list\n" "$_bsv_label" >&2
        return 1
    fi
    _bsv_rest=$_bsv_csv
    _bsv_seen="$_bsv_nl"
    _bsv_allowed_nl="$_bsv_nl$_bsv_allowed$_bsv_nl"
    while :; do
        case "$_bsv_rest" in
            *,*)
                _bsv_seg=${_bsv_rest%%,*}
                _bsv_rest=${_bsv_rest#*,}
                _bsv_more=1
                ;;
            *)
                _bsv_seg=$_bsv_rest
                _bsv_more=0
                ;;
        esac
        case "$_bsv_seg" in
            "")
                printf "invalid %s selector '<empty>': empty comma-separated segment in '%s'\n" \
                    "$_bsv_label" "$_bsv_csv" >&2
                _bsv_failed=1
                ;;
            *[!A-Za-z0-9_.-]*)
                printf "invalid %s selector '%s': characters outside [A-Za-z0-9_.-] in '%s'\n" \
                    "$_bsv_label" "$_bsv_seg" "$_bsv_csv" >&2
                _bsv_failed=1
                ;;
            .*|*..*)
                printf "invalid %s selector '%s': path-like or hidden name in '%s'\n" \
                    "$_bsv_label" "$_bsv_seg" "$_bsv_csv" >&2
                _bsv_failed=1
                ;;
            *)
                case "$_bsv_seen" in
                    *"$_bsv_nl$_bsv_seg$_bsv_nl"*)
                        printf "invalid %s selector '%s': duplicate selector '%s' in '%s'\n" \
                            "$_bsv_label" "$_bsv_seg" "$_bsv_seg" "$_bsv_csv" >&2
                        _bsv_failed=1
                        ;;
                esac
                case "$_bsv_allowed_nl" in
                    *"$_bsv_nl$_bsv_seg$_bsv_nl"*) ;;
                    *)
                        printf "invalid %s selector '%s': unknown benchmark case in '%s'\n" \
                            "$_bsv_label" "$_bsv_seg" "$_bsv_csv" >&2
                        _bsv_failed=1
                        ;;
                esac
                _bsv_seen="${_bsv_seen}${_bsv_seg}${_bsv_nl}"
                ;;
        esac
        [ "$_bsv_more" -eq 1 ] || break
    done
    return "$_bsv_failed"
}

# bench_show_logs STDOUT STDERR
#   Print the non-empty logs, indented, to stderr.
bench_show_logs() {
    if [ -s "$1" ]; then
        echo "stdout:" >&2
        sed 's/^/  /' "$1" >&2 || true
    fi
    if [ -s "$2" ]; then
        echo "stderr:" >&2
        sed 's/^/  /' "$2" >&2 || true
    fi
}

# bench_build BIN STDOUT STDERR MESSAGE COMMAND...
#   Run the build COMMAND with its logs in STDOUT and STDERR. A failed build
#   shows the logs and fails with MESSAGE; BIN must then be executable.
bench_build() {
    _bb_bin=$1
    _bb_out=$2
    _bb_err=$3
    _bb_msg=$4
    shift 4
    if ! "$@" >"$_bb_out" 2>"$_bb_err"; then
        bench_show_logs "$_bb_out" "$_bb_err"
        fail "$_bb_msg"
    fi
    [ -x "$_bb_bin" ] || fail "$_bb_msg: no executable at $_bb_bin"
}

# bench_cachegrind LABEL CGOUT STDOUT STDERR COMMAND...
#   Run COMMAND, a Cachegrind invocation writing CGOUT, with its logs in STDOUT
#   and STDERR. Set BENCH_STATUS to its exit status and BENCH_IR to the Ir
#   total in CGOUT; missing or unparsable output and a zero count fail.
bench_cachegrind() {
    _bc_label=$1
    _bc_cgout=$2
    _bc_out=$3
    _bc_err=$4
    shift 4
    set +e
    "$@" >"$_bc_out" 2>"$_bc_err"
    BENCH_STATUS=$?
    set -e
    [ -s "$_bc_cgout" ] || {
        bench_show_logs "$_bc_out" "$_bc_err"
        fail "cachegrind did not write output for $_bc_label"
    }
    BENCH_IR=$(awk '
        /^events:/ {
            ir_col = 0
            for (i = 2; i <= NF; i++) {
                if ($i == "Ir") ir_col = i - 1
            }
        }
        /^summary:/ && ir_col > 0 {
            value = $(ir_col + 1)
            gsub(/,/, "", value)
            print value
            found = 1
            exit
        }
        END { if (!found) exit 1 }
    ' "$_bc_cgout") || {
        bench_show_logs "$_bc_out" "$_bc_err"
        fail "could not parse Ir for $_bc_label from $_bc_cgout"
    }
    case "$BENCH_IR" in
        "" | 0* | *[!0-9]*) fail "Ir is not a positive count for $_bc_label: $BENCH_IR" ;;
    esac
}

# benchmark_manifest_read DIR SUITE
#   Validate every per-benchmark manifest `<case>.tsv` under DIR and print
#   SUITE's cases as a deterministic LC_ALL=C CSV. A manifest is one row,
#   `suites<TAB>csv`, from {benchmark, optimization-opt2, instruction-main,
#   instruction-heavy, realistic-kernel}, non-empty and without duplicates:
#     - instruction-main and instruction-heavy are disjoint
#     - instruction-heavy is disjoint from benchmark
#     - realistic-kernel is a subset of instruction-main
#   No manifest holds a count: TypeLisp Ir is owned by CI's
#   `insn-exec-reference` artifact and self_compile by scripts/self-compile.sh.
benchmark_manifest_read() {
    _bmr_dir=$1
    _bmr_suite=$2

    [ -d "$_bmr_dir" ] || {
        echo "missing benchmark manifest directory: $_bmr_dir" >&2
        return 1
    }

    set --
    for _bmr_file in $(LC_ALL=C; for _bmr_f in "$_bmr_dir"/*.tsv; do [ -f "$_bmr_f" ] && printf '%s\n' "$_bmr_f"; done | LC_ALL=C sort); do
        set -- "$@" "$_bmr_file"
    done
    [ "$#" -gt 0 ] || {
        echo "no benchmark manifests found in $_bmr_dir" >&2
        return 1
    }

    LC_ALL=C awk -F '\t' -v wanted="$_bmr_suite" '
        function problem(file, message) {
            print file ": " message > "/dev/stderr"
            failed = 1
        }
        function base_case(path,    s) {
            s = path
            sub(/^.*\//, "", s)
            sub(/\.tsv$/, "", s)
            return s
        }
        function finish_file(    s) {
            if (cur_file == "") return
            if (!has_suites) {
                problem(cur_file, "missing suites row")
            }
            if (cur_suite["instruction-main"] && cur_suite["instruction-heavy"]) {
                problem(cur_file, "case belongs to both instruction-main and instruction-heavy: " cur_case)
            }
            if (cur_suite["instruction-heavy"] && cur_suite["benchmark"]) {
                problem(cur_file, "instruction-heavy case also belongs to benchmark: " cur_case)
            }
            if (cur_suite["realistic-kernel"] && !cur_suite["instruction-main"]) {
                problem(cur_file, "realistic kernel missing from instruction-main: " cur_case)
            }
            for (s in cur_suite) delete cur_suite[s]
        }
        BEGIN {
            n = split("benchmark optimization-opt2 instruction-main instruction-heavy realistic-kernel", names, " ")
            for (i = 1; i <= n; i++) known[names[i]] = 1
        }
        FNR == 1 {
            finish_file()
            cur_file = FILENAME
            cur_case = base_case(FILENAME)
            has_suites = 0
            if (cur_case !~ /^[A-Za-z0-9_.-]+$/) {
                problem(cur_file, "invalid case name: " cur_case)
            }
            if (seen_case[cur_case]++) {
                problem(cur_file, "duplicate case manifest: " cur_case)
            }
        }
        {
            sub(/\r$/, "")
            if ($0 == "") next
            if (NF != 2) {
                problem(cur_file, "row " FNR " must have exactly two tab-separated fields")
                next
            }
            if ($1 != "suites") {
                problem(cur_file, "unexpected key on row " FNR ": " $1 "; a manifest holds only its suites row")
                next
            }
            if (has_suites) {
                problem(cur_file, "duplicate suites row")
                next
            }
            has_suites = 1
            if ($2 == "") {
                problem(cur_file, "empty suites list")
                next
            }
            n = split($2, sarr, ",")
            for (i = 1; i <= n; i++) {
                s = sarr[i]
                if (!(s in known)) {
                    problem(cur_file, "unknown suite: " s)
                    continue
                }
                if (cur_suite[s]++) {
                    problem(cur_file, "duplicate suite " s)
                    continue
                }
                if (s == wanted) {
                    selected[++selected_count] = cur_case
                }
            }
        }
        END {
            finish_file()
            if (!(wanted in known)) {
                problem("benchmark_ci_case_csv", "unknown requested suite: " wanted)
            } else if (!failed && selected_count == 0) {
                problem("benchmark_ci_case_csv", "no cases for suite: " wanted)
            }
            if (failed) exit 1
            for (i = 1; i <= selected_count; i++) {
                printf "%s%s", i == 1 ? "" : ",", selected[i]
            }
            print ""
        }
    ' "$@"
}

# benchmark_ci_case_csv ROOT SUITE
#   Print SUITE's cases from per-benchmark manifests under perf/benchmarks/*.tsv
#   as a deterministic LC_ALL=C CSV.
benchmark_ci_case_csv() {
    benchmark_manifest_read "$1/perf/benchmarks" "$2"
}
