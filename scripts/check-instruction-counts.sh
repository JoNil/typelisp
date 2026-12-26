#!/usr/bin/env sh
set -eu

# check-instruction-counts.sh - Linux Cachegrind benchmark correctness &
# informational instruction-count reporting.
#
# Per-benchmark files under `perf/benchmarks/<case>.tsv` hold suite membership.
# Every measured case must reproduce the output of its baseline.c under stock
# `clang -O2` (scripts/measure-instruction-counts.sh).
#
# `.github/workflows/self-compile-reference.yml` publishes `insn-exec-reference`
# on push to `main`. PR CI compares each TypeLisp benchmark informatively against
# main's nearest comparable reference without waiting, without declaration files,
# and without failing on instruction-count increases or speedups.

INSN_TOOL_DIR=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
ROOT=${TYPELISP_INSN_EXEC_ROOT:-$(CDPATH= cd -- "$INSN_TOOL_DIR/.." && pwd)}
cd "$ROOT"
. "$INSN_TOOL_DIR/lib-gate.sh"
. "$INSN_TOOL_DIR/lib-benchmark.sh"
. "$INSN_TOOL_DIR/lib-self-compile.sh"

INSN_REF_SCHEMA=typelisp-insn-exec-reference/1
INSN_REF_ARTIFACT=insn-exec-reference
INSN_COMPARABLE_KEYS="procedure key.image_os key.valgrind key.as key.ld key.arch authority"
INSN_REF_REQUIRED_KEYS="schema commit tree role authority procedure compiler_sha256 compiler_commit key.image_os key.valgrind key.as key.ld key.arch info.image_version info.cpu"
INSN_API_ATTEMPTS=2
INSN_ANCESTOR_WALK_LIMIT=${TYPELISP_INSN_EXEC_ANCESTOR_WALK_LIMIT:-10}

insn_log() {
    printf '[ir-check] %s\n' "$*" >&2
}

insn_fail() {
    insn_log "$*"
    exit 1
}

insn_in_actions() {
    [ "${GITHUB_ACTIONS:-}" = true ]
}

insn_summary() {
    if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
        printf '%s\n' "$*" >> "$GITHUB_STEP_SUMMARY"
    fi
}

usage() {
    cat <<'EOF'
usage:
  scripts/check-instruction-counts.sh [options] [typelisp-seed]
  scripts/check-instruction-counts.sh reference --compiler PATH [--jobs N] [--output DIR]
  scripts/check-instruction-counts.sh finalize-ci
  scripts/check-instruction-counts.sh --self-test

Options (default check mode):
  --suite SUITE          Benchmark suite: instruction-main (default) or instruction-heavy
  --benchmarks LIST      Explicit comma-separated benchmark names (overrides --suite)
  --runs N               Cachegrind runs per metric (default: 1)
  --jobs N               Parallel benchmark workers (default: 1)
  --output DIR           Work directory (default: target/instruction-count-check)
  --cached-base-only     In GitHub Actions PR CI, check base once and defer to finalize-ci
                         if the base reference is not ready yet
  --base-ref FILE        Compare TypeLisp Ir informatively against a local reference TSV
  --write-reference FILE Measure selected cases and write a local TypeLisp reference TSV
  --benchmarks-only      Accepted for compatibility
  --self-test            Run host-independent comparison and lookup fixture tests and exit
  -h, --help             Show this help

Environment:
  TYPELISP_BIN                  Seed compiler when no argument is given
  TYPELISP_IR_CHECK_COMPILER    Prebuilt stage2 compiler (skips internal stage2 build)
  TYPELISP_IR_CHECK_RUNS        Default --runs
  TYPELISP_IR_CHECK_JOBS        Default --jobs
  TYPELISP_IR_CHECK_BENCHMARKS  Default --benchmarks
  TYPELISP_IR_CHECK_OUT         Default --output
EOF
}

# --- identity helpers -------------------------------------------------------

insn_first_line() {
    "$@" 2>/dev/null | sed -n '1{s/[[:space:]]*$//;p;}' || true
}

insn_procedure_hash() {
    for _iph_file in $SC_PROCEDURE_FILES; do
        [ -f "$ROOT/$_iph_file" ] || insn_fail "measurement procedure file missing: $_iph_file"
        printf '%s\t%s\n' "$_iph_file" "$(git hash-object -- "$ROOT/$_iph_file")"
    done | sha256sum | cut -c1-64
}

insn_cpu_model() {
    if [ -r /proc/cpuinfo ]; then
        awk -F ': *' '/^model name/ { print $2; exit }' /proc/cpuinfo
    else
        echo unknown
    fi
}

insn_authority() {
    if insn_in_actions && [ "${RUNNER_ENVIRONMENT:-}" = github-hosted ]; then
        echo hosted
    else
        echo local
    fi
}

insn_write_meta() {
    _iwm_compiler=$1
    _iwm_role=$2
    _iwm_out=$3
    _iwm_commit=$(git rev-parse HEAD)
    _iwm_tree=$(git rev-parse 'HEAD^{tree}')
    _iwm_stamp=$("$_iwm_compiler" --version 2>/dev/null | awk 'NR == 1 && $1 == "typelisp" { print $2 }')
    if [ -z "$_iwm_stamp" ]; then
        if insn_in_actions; then
            insn_fail "measured compiler reports no build commit (--version): $_iwm_compiler"
        fi
        _iwm_stamp=$_iwm_commit
    elif insn_in_actions && [ "$_iwm_stamp" != "$_iwm_commit" ]; then
        insn_fail "measured compiler was built from $_iwm_stamp, not checkout $_iwm_commit"
    fi
    mkdir -p "$(dirname -- "$_iwm_out")"
    {
        sc_record_line schema "$INSN_REF_SCHEMA"
        sc_record_line commit "$_iwm_commit"
        sc_record_line tree "$_iwm_tree"
        sc_record_line role "$_iwm_role"
        sc_record_line authority "$(insn_authority)"
        sc_record_line procedure "$(insn_procedure_hash)"
        sc_record_line compiler_sha256 "$(sha256sum "$_iwm_compiler" | cut -c1-64)"
        sc_record_line compiler_commit "$_iwm_stamp"
        sc_record_line key.image_os "${ImageOS:-unknown}"
        sc_record_line key.valgrind "$(insn_first_line valgrind --version)"
        sc_record_line key.as "$(insn_first_line as --version)"
        sc_record_line key.ld "$(insn_first_line ld --version)"
        sc_record_line key.arch "${RUNNER_ARCH:-$(uname -m)}"
        sc_record_line info.image_version "${ImageVersion:-unknown}"
        sc_record_line info.cpu "$(insn_cpu_model)"
        sc_record_line info.kernel "$(uname -r)"
        sc_record_line info.valgrind_package "$(dpkg-query -W -f='${Version}' valgrind 2>/dev/null || echo unknown)"
        sc_record_line info.runner_environment "${RUNNER_ENVIRONMENT:-local}"
        sc_record_line run.repository "${GITHUB_REPOSITORY:-local}"
        sc_record_line run.id "${GITHUB_RUN_ID:-local}"
        sc_record_line run.attempt "${GITHUB_RUN_ATTEMPT:-local}"
        sc_record_line run.workflow_ref "${GITHUB_WORKFLOW_REF:-local}"
        sc_record_line run.event "${GITHUB_EVENT_NAME:-local}"
        sc_record_line run.job "${GITHUB_JOB:-local}"
        sc_record_line run.sha "${GITHUB_SHA:-local}"
        sc_record_line measured_at "$(date -u +%Y-%m-%dT%H:%M:%SZ)"
    } > "$_iwm_out"
}

# --- pure validation & informational comparison -----------------------------

insn_record_validate() {
    [ -f "$1" ] || { echo "missing record $1"; return 1; }
    awk -F '\t' -v required="$INSN_REF_REQUIRED_KEYS" -v schema="$INSN_REF_SCHEMA" '
        function problem(message) { print "record " ARGV[1] " " message; exit 1 }
        BEGIN {
            while ((getline line < ARGV[1]) > 0) {
                sub(/\r$/, "", line)
                if (line == "") continue
                pos = index(line, "\t")
                key = pos ? substr(line, 1, pos - 1) : line
                val = pos ? substr(line, pos + 1) : ""
                if (key ~ /^self_compile\//) problem("carries forbidden self_compile row " key)
                if (key ~ /^benchmark\/typelisp\//) {
                    if (seen_bench[key]++) problem("has duplicate row " key)
                    if (val !~ /^[1-9][0-9]*$/ || length(val) > 15) problem("has malformed ir_count for " key)
                    bench_count++
                } else if (!(key in rec)) {
                    rec[key] = "x" val
                }
            }
            close(ARGV[1])
            n = split(required, keys, " ")
            for (i = 1; i <= n; i++) {
                k = keys[i]
                if (!(k in rec)) problem("lacks " k)
                if (length(substr(rec[k], 2)) == 0) problem("has an empty " k)
            }
            if (rec["schema"] != "x" schema) problem("has schema " substr(rec["schema"], 2) ", expected " schema)
            for (i = 1; i <= 2; i++) {
                k = i == 1 ? "commit" : "tree"
                sha = substr(rec[k], 2)
                if (length(sha) != 40 || sha ~ /[^0-9a-f]/) problem("has malformed " k)
            }
            if (rec["compiler_commit"] != rec["commit"]) {
                problem("measured compiler stamped " substr(rec["compiler_commit"], 2) ", not its commit")
            }
            if (bench_count == 0) problem("has no benchmark/typelisp rows")
            if (ARGC > 2) {
                wants = ""
                for (i = 2; i < ARGC; i++) {
                    if (rec["role"] == "x" ARGV[i]) ok = 1
                    wants = wants (i == 2 ? "" : " ") ARGV[i]
                }
                if (!ok) problem("has role " substr(rec["role"], 2) ", expected one of: " wants)
            }
            exit 0
        }
    ' "$@"
}

insn_records_comparable() {
    awk -v keys="$INSN_COMPARABLE_KEYS" "$SC_RECORD_AWK"'
        BEGIN {
            record_read(ARGV[1], 1)
            record_read(ARGV[2], 2)
            n = split(keys, names, " ")
            for (i = 1; i <= n; i++) {
                key = names[i]
                a = ((1 SUBSEP key) in rec) ? rec[1, key] : "x<missing>"
                b = ((2 SUBSEP key) in rec) ? rec[2, key] : "x<missing>"
                if (a != b || a == "xunknown" || a == "x<missing>") {
                    print key ": " substr(a, 2) " | " substr(b, 2)
                    bad = 1
                }
            }
            exit bad ? 1 : 0
        }' "$1" "$2"
}

insn_reference_record_provenance_check() {
    _irrc_ref=$1
    _irrc_status=0
    _irrc_msg=$(insn_record_validate "$_irrc_ref" "$6") || { echo "$_irrc_msg"; return 1; }
    [ "$(sc_record_get "$_irrc_ref" commit)" = "$5" ] || {
        echo "record commit $(sc_record_get "$_irrc_ref" commit) is not $5"
        _irrc_status=1
    }
    [ "$(sc_record_get "$_irrc_ref" authority)" = hosted ] || {
        echo "record authority is $(sc_record_get "$_irrc_ref" authority), not hosted"
        _irrc_status=1
    }
    sc_same_repository "$(sc_record_get "$_irrc_ref" run.repository 2>/dev/null || true)" "$2" || {
        echo "record repository $(sc_record_get "$_irrc_ref" run.repository 2>/dev/null || true) is not $2"
        _irrc_status=1
    }
    [ "$(sc_record_get "$_irrc_ref" run.id 2>/dev/null || true)" = "$3" ] || {
        echo "record run $(sc_record_get "$_irrc_ref" run.id 2>/dev/null || true) is not producer run $3"
        _irrc_status=1
    }
    [ "$(sc_record_get "$_irrc_ref" run.attempt 2>/dev/null || true)" = "$4" ] || {
        echo "record attempt $(sc_record_get "$_irrc_ref" run.attempt 2>/dev/null || true) is not producer attempt $4"
        _irrc_status=1
    }
    [ "$(sc_record_get "$_irrc_ref" run.event 2>/dev/null || true)" = push ] || {
        echo "record event $(sc_record_get "$_irrc_ref" run.event 2>/dev/null || true) is not push"
        _irrc_status=1
    }
    sc_same_workflow_ref "$(sc_record_get "$_irrc_ref" run.workflow_ref 2>/dev/null || true)" "$2" || {
        echo "record workflow $(sc_record_get "$_irrc_ref" run.workflow_ref 2>/dev/null || true) is not $2/$SC_REFERENCE_WORKFLOW@refs/heads/main"
        _irrc_status=1
    }
    return "$_irrc_status"
}

insn_reference_record_check() {
    _irrc_all_status=0
    _irrc_msg=$(insn_record_validate "$1" "$7") || { echo "$_irrc_msg"; return 1; }
    insn_reference_record_provenance_check "$1" "$3" "$4" "$5" "$6" "$7" || _irrc_all_status=1
    if ! _irrc_diff=$(insn_records_comparable "$2" "$1"); then
        printf '%s\n' "$_irrc_diff" | sed 's/^/identity differs: /'
        _irrc_all_status=1
    fi
    return "$_irrc_all_status"
}

# Informational TypeLisp comparison (`benchmark/typelisp/<case>`):
#   - now == base: ok
#   - now <  base: IMPROVEMENT (informational, exit 0)
#   - now >  base: INCREASE    (informational, exit 0)
#   - missing in base: new-benchmark (informational, exit 0)
#   - missing-current / extra-current: harness error (exit 1)
INSN_TL_COMPARE_AWK="$SC_BN_AWK"'
function pct_str(delta, base) {
    if ((base + 0) == 0) return "n/a"
    return sprintf("%+.6f%%", ((delta + 0.0) * 100.0) / (base + 0.0))
}
function signed_bn(v) {
    v = bn_strip(v)
    if (v == "0" || substr(v, 1, 1) == "-") return v
    return "+" v
}
BEGIN {
    ns = split(benchmarks, sarr, ",")
    for (i = 1; i <= ns; i++) {
        if (sarr[i] != "" && !seen_sel[sarr[i]]++) {
            sel_order[++sel_count] = sarr[i]
            selected[sarr[i]] = 1
        }
    }
}
{
    sub(/\r$/, "")
    if ($0 == "" || NF < 2) next
    if (FILENAME == ARGV[1]) {
        if ($1 ~ /^benchmark\/typelisp\//) base[$1] = $2
    } else if (FILENAME == ARGV[2]) {
        if ($1 ~ /^benchmark\/typelisp\//) {
            cur[$1] = $2
            cur_order[++cur_count] = $1
        }
    }
}
END {
    print "metric | baseline | current | delta | pct | status"
    failed = 0
    for (i = 1; i <= sel_count; i++) {
        cname = sel_order[i]
        m = "benchmark/typelisp/" cname
        if (!(m in cur)) {
            print m " | " ((m in base) ? base[m] : "<missing>") " | <missing> | n/a | n/a | missing-current"
            if (result_out != "") {
                printf "%s\t%s\t<missing>\tn/a\tn/a\tmissing-current\t-\t%s\t%s\t%s\t%s\n", \
                    m, ((m in base) ? base[m] : "<missing>"), suite, base_commit, head_commit, base_source >> result_out
            }
            failed = 1
            continue
        }
        now = cur[m]
        if (!(m in base)) {
            print m " | <new> | " now " | n/a | n/a | new-benchmark"
            if (result_out != "") {
                printf "%s\t<new>\t%s\tn/a\tn/a\tnew-benchmark\t-\t%s\t%s\t%s\t%s\n", \
                    m, now, suite, base_commit, head_commit, base_source >> result_out
            }
            continue
        }
        b = base[m]
        delta = bn_sub(now, b)
        cmp = bn_cmp(delta, "0")
        if (cmp == 0) {
            status = "ok"
        } else if (cmp < 0) {
            status = "IMPROVEMENT"
        } else {
            status = "INCREASE"
        }
        sdelta = signed_bn(delta)
        spct = pct_str(delta, b)
        print m " | " b " | " now " | " sdelta " | " spct " | " status
        if (result_out != "") {
            printf "%s\t%s\t%s\t%s\t%s\t%s\t-\t%s\t%s\t%s\t%s\n", \
                m, b, now, sdelta, spct, status, suite, base_commit, head_commit, base_source >> result_out
        }
    }
    for (i = 1; i <= cur_count; i++) {
        m = cur_order[i]
        cname = substr(m, length("benchmark/typelisp/") + 1)
        if (!(cname in selected)) {
            print m " | <missing> | " cur[m] " | n/a | n/a | extra-current"
            failed = 1
        }
    }
    if (result_out != "") close(result_out)
    exit failed ? 1 : 0
}
'

compare_tl_counts() {
    _ctc_base=$1
    _ctc_cur=$2
    _ctc_cases=$3
    _ctc_res=${4:-}
    _ctc_suite=${5:-}
    _ctc_bsha=${6:-local}
    _ctc_hsha=${7:-local}
    _ctc_src=${8:-local}
    awk -F '	' \
        -v benchmarks="$_ctc_cases" \
        -v result_out="$_ctc_res" \
        -v suite="$_ctc_suite" \
        -v base_commit="$_ctc_bsha" \
        -v head_commit="$_ctc_hsha" \
        -v base_source="$_ctc_src" \
        "$INSN_TL_COMPARE_AWK" "$_ctc_base" "$_ctc_cur"
}

all_instruction_cases_csv() {
    _aic_main=$(benchmark_ci_case_csv "$ROOT" instruction-main) || return 1
    _aic_heavy=$(benchmark_ci_case_csv "$ROOT" instruction-heavy) || return 1
    printf '%s,%s\n' "$_aic_main" "$_aic_heavy" | tr ',' '\n' | LC_ALL=C sort -u | paste -sd, -
}

# --- GitHub API helpers (overridable by --self-test) ------------------------

insn_api() {
    _ia_try=1
    while :; do
        if gh api -H 'Accept: application/vnd.github+json' "$1" > "$2.attempt-$_ia_try" \
            2> "$2.attempt-$_ia_try.stderr" &&
            jq -e . "$2.attempt-$_ia_try" >/dev/null 2>&1; then
            cp "$2.attempt-$_ia_try" "$2"
            return 0
        fi
        [ "$_ia_try" -lt "$INSN_API_ATTEMPTS" ] || return 1
        _ia_try=$((_ia_try + 1))
        sleep 5
    done
}

insn_download_artifact() {
    mkdir -p "$2" || return 1
    gh api -H 'Accept: application/vnd.github+json' \
        "repos/$GITHUB_REPOSITORY/actions/artifacts/$1/zip" > "$2.zip" 2> "$2.zip.stderr" &&
        unzip -q -o "$2.zip" -d "$2"
}

insn_api_first_parent() {
    _iafp_c=$1
    _iafp_out=$2
    if _iafp_p=$(git rev-parse --verify -q "$_iafp_c^1" 2>/dev/null) && sc_is_sha "$_iafp_p"; then
        printf '%s\n' "$_iafp_p"
        return 0
    fi
    insn_api "repos/$GITHUB_REPOSITORY/commits/$_iafp_c" "$_iafp_out" || return 1
    _iafp_p=$(jq -r '.parents[0].sha // empty' "$_iafp_out" 2>/dev/null || true)
    sc_is_sha "$_iafp_p" || return 1
    printf '%s\n' "$_iafp_p"
}

insn_resolve_reference() {
    _irr_commit=$1
    _irr_head_meta=$2
    _irr_dest=$3
    mkdir -p "$_irr_dest"
    : > "$_irr_dest/reasons"
    INSN_REF_RUN=
    INSN_REF_ATTEMPT=
    if ! insn_api "repos/$GITHUB_REPOSITORY/actions/workflows/$(basename "$SC_REFERENCE_WORKFLOW")/runs?event=push&branch=main&head_sha=$_irr_commit&per_page=50" \
        "$_irr_dest/runs.json"; then
        INSN_REF_STATUS=api-error
        echo "reference: listing runs for $_irr_commit failed" >> "$_irr_dest/reasons"
        return 0
    fi
    if ! _irr_sel=$(sc_select_reference_run "$_irr_dest/runs.json" "$GITHUB_REPOSITORY" "$_irr_commit"); then
        INSN_REF_STATUS=api-error
        echo "reference: invalid runs JSON for $_irr_commit" >> "$_irr_dest/reasons"
        return 0
    fi
    if [ -z "$_irr_sel" ]; then
        INSN_REF_STATUS=absent
        echo "reference: no push-to-main run of $SC_REFERENCE_WORKFLOW for $_irr_commit" >> "$_irr_dest/reasons"
        return 0
    fi
    INSN_REF_RUN=$(printf '%s' "$_irr_sel" | cut -f1)
    _irr_runstatus=$(printf '%s' "$_irr_sel" | cut -f3)
    if ! insn_api "repos/$GITHUB_REPOSITORY/actions/runs/$INSN_REF_RUN/jobs?filter=all&per_page=100" \
        "$_irr_dest/jobs.json"; then
        INSN_REF_STATUS=api-error
        echo "reference: listing jobs of run $INSN_REF_RUN failed" >> "$_irr_dest/reasons"
        return 0
    fi
    if ! _irr_jobstate=$(sc_job_latest "$_irr_dest/jobs.json" "$SC_REFERENCE_JOB_NAME"); then
        INSN_REF_STATUS=api-error
        echo "reference: invalid jobs JSON for run $INSN_REF_RUN" >> "$_irr_dest/reasons"
        return 0
    fi
    INSN_REF_ATTEMPT=$(printf '%s' "$_irr_jobstate" | cut -f1)
    _irr_jobstatus=$(printf '%s' "$_irr_jobstate" | cut -f2)
    _irr_jobconc=$(printf '%s' "$_irr_jobstate" | cut -f3)
    if [ -z "$_irr_jobstate" ] && [ "$_irr_runstatus" = completed ]; then
        INSN_REF_STATUS=rejected
        echo "reference: completed run $INSN_REF_RUN lacks job '$SC_REFERENCE_JOB_NAME'" >> "$_irr_dest/reasons"
        return 0
    fi
    if [ -z "$_irr_jobstate" ] || [ "$_irr_jobstatus" != completed ]; then
        case "$_irr_jobstatus" in
            in_progress) INSN_REF_STATUS=in_progress ;;
            *) INSN_REF_STATUS=queued ;;
        esac
        echo "reference: job '$SC_REFERENCE_JOB_NAME' of run $INSN_REF_RUN is ${_irr_jobstatus:-not started}" >> "$_irr_dest/reasons"
        return 0
    fi
    if [ "$_irr_jobconc" != success ]; then
        INSN_REF_STATUS=rejected
        echo "reference: job '$SC_REFERENCE_JOB_NAME' concluded $_irr_jobconc" >> "$_irr_dest/reasons"
        return 0
    fi
    if ! insn_api "repos/$GITHUB_REPOSITORY/actions/runs/$INSN_REF_RUN/artifacts?name=$INSN_REF_ARTIFACT&per_page=100" \
        "$_irr_dest/artifacts.json"; then
        INSN_REF_STATUS=api-error
        echo "reference: listing artifacts of run $INSN_REF_RUN failed" >> "$_irr_dest/reasons"
        return 0
    fi
    _irr_id=$(sc_select_artifact "$_irr_dest/artifacts.json" "$INSN_REF_ARTIFACT" "$INSN_REF_RUN")
    if [ -z "$_irr_id" ]; then
        INSN_REF_STATUS=absent
        echo "reference: run $INSN_REF_RUN has no unexpired $INSN_REF_ARTIFACT artifact" >> "$_irr_dest/reasons"
        return 0
    fi
    if ! insn_download_artifact "$_irr_id" "$_irr_dest/artifact"; then
        INSN_REF_STATUS=api-error
        echo "reference: downloading $INSN_REF_ARTIFACT from run $INSN_REF_RUN failed" >> "$_irr_dest/reasons"
        return 0
    fi
    if ! _irr_prov_probs=$(insn_reference_record_provenance_check "$_irr_dest/artifact/record.tsv" \
        "$GITHUB_REPOSITORY" "$INSN_REF_RUN" "$INSN_REF_ATTEMPT" "$_irr_commit" reference); then
        INSN_REF_STATUS=rejected
        printf '%s\n' "$_irr_prov_probs" | sed 's/^/reference: /' >> "$_irr_dest/reasons"
        return 0
    fi
    if ! _irr_diff=$(insn_records_comparable "$_irr_head_meta" "$_irr_dest/artifact/record.tsv"); then
        INSN_REF_STATUS=rejected
        printf '%s\n' "$_irr_diff" | sed 's/^/reference: identity differs: /' >> "$_irr_dest/reasons"
        return 0
    fi
    cp "$_irr_dest/artifact/record.tsv" "$_irr_dest/record.tsv"
    INSN_REF_STATUS=ok
}

# --- subcommand: reference (self-compile-reference.yml measure job) ---------

insn_cmd_reference() {
    _icr_compiler=
    _icr_jobs=4
    _icr_out=target/insn-exec/reference
    while [ "$#" -gt 0 ]; do
        case "$1" in
            --compiler) [ "$#" -ge 2 ] || insn_fail "missing value for --compiler"; _icr_compiler=$2; shift 2 ;;
            --jobs) [ "$#" -ge 2 ] || insn_fail "missing value for --jobs"; _icr_jobs=$2; shift 2 ;;
            --output) [ "$#" -ge 2 ] || insn_fail "missing value for --output"; _icr_out=$2; shift 2 ;;
            -h | --help) usage; exit 0 ;;
            *) insn_fail "unknown reference option: $1" ;;
        esac
    done
    [ -n "$_icr_compiler" ] || insn_fail "reference requires --compiler PATH"
    case "$_icr_compiler" in /*) ;; *) _icr_compiler="$ROOT/$_icr_compiler" ;; esac
    [ -x "$_icr_compiler" ] || insn_fail "compiler is not executable: $_icr_compiler"
    case "$(realpath -m -- "$_icr_out")" in
        "$(realpath -m -- "$ROOT")/target/"*) ;;
        *) insn_fail "--output must be inside this checkout's target/ scratch root: $_icr_out" ;;
    esac

    _icr_cases=$(all_instruction_cases_csv) || exit 1
    rm -rf -- "${_icr_out:?}"
    mkdir -p "$_icr_out"

    insn_log "reference: measuring all instruction-gated cases ($_icr_jobs workers)"
    env -i PATH="$PATH" HOME="${HOME:-}" LC_ALL=C \
        scripts/measure-instruction-counts.sh \
        --runs 1 \
        --jobs "$_icr_jobs" \
        --cases "$_icr_cases" \
        --output "$_icr_out/measure" \
        --benchmarks-only \
        "$_icr_compiler"

    insn_write_meta "$_icr_compiler" reference "$_icr_out/record.tsv"
    awk -F '\t' '
        BEGIN { OFS = "\t" }
        NR > 1 && $1 == "benchmark/typelisp" { print $1 "/" $2, $3 }
    ' "$_icr_out/measure/summary.tsv" | LC_ALL=C sort >> "$_icr_out/record.tsv"

    _icr_vmsg=$(insn_record_validate "$_icr_out/record.tsv" reference) || insn_fail "$_icr_vmsg"

    if insn_in_actions; then
        if [ "${GITHUB_EVENT_NAME:-}" = push ]; then
            _icr_probs=$(insn_reference_record_check "$_icr_out/record.tsv" "$_icr_out/record.tsv" \
                "$GITHUB_REPOSITORY" "${GITHUB_RUN_ID:-}" "${GITHUB_RUN_ATTEMPT:-}" \
                "$(git rev-parse HEAD)" reference) ||
                insn_fail "this push record would be rejected by consumers: $_icr_probs"
        else
            if insn_reference_record_check "$_icr_out/record.tsv" "$_icr_out/record.tsv" \
                "$GITHUB_REPOSITORY" "${GITHUB_RUN_ID:-}" "${GITHUB_RUN_ATTEMPT:-}" \
                "$(git rev-parse HEAD)" reference > "$_icr_out/dry-run-rejection.txt"; then
                insn_fail "a $GITHUB_EVENT_NAME record would be accepted as a reference"
            fi
            insn_log "dry run ($GITHUB_EVENT_NAME): consumers reject this record:"
            sed 's/^/  /' "$_icr_out/dry-run-rejection.txt" >&2
        fi
    fi

    _icr_count=$(awk -F '\t' '$1 ~ /^benchmark\/typelisp\// { c++ } END { print c + 0 }' "$_icr_out/record.tsv")
    insn_summary "### insn-exec reference"
    insn_summary ""
    insn_summary "\`$(git rev-parse HEAD)\`: $_icr_count TypeLisp benchmarks recorded (${GITHUB_EVENT_NAME:-local})"
    insn_log "published $_icr_count TypeLisp benchmark counts -> $_icr_out/record.tsv"
}

# --- informational PR suite evaluator ---------------------------------------

insn_evaluate_pr_suite() {
    _ieps_dir=$1
    _ieps_suite=$2
    _ieps_cases=$3
    _ieps_base=$4
    _ieps_head=$5
    _ieps_base_tl=$6
    _ieps_base_src=$7

    _ieps_res="$_ieps_dir/result.tsv"
    printf 'metric\tbase_ir\thead_ir\tdelta\tpct\tstatus\tdeclared_max_ir\tsuite\tbase_commit\thead_commit\tbase_source\n' > "$_ieps_res"

    _ieps_rc=0
    if ! compare_tl_counts "$_ieps_base_tl" "$_ieps_dir/current.tsv" \
        "$_ieps_cases" "$_ieps_res" "$_ieps_suite" "$_ieps_base" "$_ieps_head" "$_ieps_base_src" \
        > "$_ieps_dir/diff.txt"; then
        _ieps_rc=1
    fi

    cat "$_ieps_dir/diff.txt"
    if [ "$_ieps_rc" -eq 0 ]; then
        insn_log "$_ieps_suite informational comparison against $_ieps_base ($_ieps_base_src)"
    else
        insn_log "$_ieps_suite harness structural error against $_ieps_base ($_ieps_base_src)"
    fi

    _ieps_changed=$(awk -F '\t' 'NR > 1 && $6 != "ok" { c++ } END { print c + 0 }' "$_ieps_res")
    insn_summary "### insn-exec ($_ieps_suite, informational)"
    insn_summary ""
    insn_summary "Base: \`$_ieps_base\` ($_ieps_base_src); non-identical rows: $_ieps_changed"
    if [ "$_ieps_changed" -gt 0 ]; then
        insn_summary ""
        insn_summary "| metric | base | head | delta | pct | status |"
        insn_summary "|---|---:|---:|---:|---:|---|"
        awk -F '\t' 'NR > 1 && $6 != "ok" { printf "| `%s` | %s | %s | %s | %s | %s |\n", $1, $2, $3, $4, $5, $6 }' "$_ieps_res" >> "${GITHUB_STEP_SUMMARY:-/dev/null}"
    fi
    return "$_ieps_rc"
}

# --- subcommand: finalize-ci (ci.yml post-ci-verify step) -------------------

insn_cmd_finalize_ci() {
    if ! insn_in_actions || [ -z "${GH_TOKEN:-}" ] || [ -z "${GITHUB_REPOSITORY:-}" ]; then
        insn_log "finalize-ci: skipped outside GitHub Actions with GH_TOKEN"
        return 0
    fi

    _icfc_deferred_dirs=
    _icfc_head_meta=
    _icfc_any=0
    for _icfc_dir in target/instruction-count-check target/instruction-count-heavy; do
        if [ -f "$_icfc_dir/deferred.tsv" ]; then
            _icfc_any=1
            _icfc_deferred_dirs="$_icfc_deferred_dirs $_icfc_dir"
            [ -n "$_icfc_head_meta" ] || _icfc_head_meta="$_icfc_dir/head-meta.tsv"
        elif [ -f "$_icfc_dir/result.tsv" ]; then
            _icfc_any=1
            insn_log "reusing completed informational instruction-count report in $_icfc_dir/result.tsv"
        fi
    done

    if [ "$_icfc_any" -eq 0 ] || [ -z "$_icfc_deferred_dirs" ]; then
        return 0
    fi

    _icfc_t=$(git rev-parse HEAD)
    _icfc_parents=$(git cat-file -p HEAD | sed -n 's/^parent //p')
    if [ "$(printf '%s\n' "$_icfc_parents" | wc -l)" -ne 2 ]; then
        insn_log "finalize-ci: HEAD $_icfc_t is not a two-parent merge; skipping informational diff"
        return 0
    fi
    _icfc_b=$(printf '%s\n' "$_icfc_parents" | sed -n 1p)

    _icfc_work=target/insn-exec/finalize
    mkdir -p "$_icfc_work"

    # Look up B once, then walk up to INSN_ANCESTOR_WALK_LIMIT first-parent
    # commits on main to find the nearest published comparable reference.
    # Never wait/sleep for main or switch checkouts.
    _icfc_base_tl="$_icfc_work/base-tl.tsv"
    _icfc_eff_b=$_icfc_b
    _icfc_base_src=
    _icfc_step=0
    _icfc_cur=$_icfc_b
    _icfc_last_status=absent
    while :; do
        _icfc_refdir="$_icfc_work/reference-$_icfc_step"
        insn_resolve_reference "$_icfc_cur" "$_icfc_head_meta" "$_icfc_refdir"
        _icfc_last_status=$INSN_REF_STATUS
        if [ "$INSN_REF_STATUS" = ok ]; then
            cp "$_icfc_refdir/record.tsv" "$_icfc_base_tl"
            _icfc_eff_b=$_icfc_cur
            if [ "$_icfc_step" -eq 0 ]; then
                _icfc_base_src="reference run $INSN_REF_RUN attempt $INSN_REF_ATTEMPT"
            else
                _icfc_base_src="nearest reference run $INSN_REF_RUN attempt $INSN_REF_ATTEMPT (base +$_icfc_step)"
            fi
            break
        fi
        if [ "$_icfc_step" -ge "$INSN_ANCESTOR_WALK_LIMIT" ]; then
            break
        fi
        _icfc_next=$(insn_api_first_parent "$_icfc_cur" "$_icfc_refdir/commit.json") || break
        _icfc_cur=$_icfc_next
        _icfc_step=$((_icfc_step + 1))
    done

    if [ -z "$_icfc_base_src" ]; then
        insn_log "finalize-ci: no comparable insn-exec reference found within $INSN_ANCESTOR_WALK_LIMIT commits ($_icfc_last_status); skipping informational diff"
        for _icfc_dir in $_icfc_deferred_dirs; do
            rm -f "$_icfc_dir/deferred.tsv"
        done
        return 0
    fi

    for _icfc_dir in $_icfc_deferred_dirs; do
        _icfc_suite=$(sc_record_get "$_icfc_dir/deferred.tsv" suite)
        _icfc_cases=$(sc_record_get "$_icfc_dir/deferred.tsv" benchmarks)
        rm -f "$_icfc_dir/deferred.tsv"
        insn_evaluate_pr_suite "$_icfc_dir" "$_icfc_suite" "$_icfc_cases" \
            "$_icfc_eff_b" "$_icfc_t" "$_icfc_base_tl" "$_icfc_base_src" || true
    done
    return 0
}

# --- host-independent self-tests --------------------------------------------

self_test_tl_case() {
    _sttc_name=$1
    _sttc_base=$2
    _sttc_cur=$3
    _sttc_cases=$4
    _sttc_want_status=$5
    _sttc_want_exit=$6

    set +e
    _sttc_out=$(compare_tl_counts "$_sttc_base" "$_sttc_cur" "$_sttc_cases" 2>&1)
    _sttc_exit=$?
    set -e

    if [ "$_sttc_exit" -ne "$_sttc_want_exit" ]; then
        echo "self-test tl/$_sttc_name: exit $_sttc_exit, want $_sttc_want_exit" >&2
        echo "$_sttc_out" >&2
        return 1
    fi
    case "$_sttc_out" in
        *"$_sttc_want_status"*) ;;
        *)
            echo "self-test tl/$_sttc_name: missing status '$_sttc_want_status'" >&2
            echo "$_sttc_out" >&2
            return 1
            ;;
    esac
}

self_test() {
    unset GIT_DIR GIT_WORK_TREE
    mkdir -p "$ROOT/target/exp/ir-check-self-test"
    SELF_TEST_DIR=$(mktemp -d "$ROOT/target/exp/ir-check-self-test/run.XXXXXX")
    _st_status=0

    # 1. Informational TypeLisp comparison: equal, speedup, +1 Ir increase, and
    #    new benchmarks all exit 0; structural harness mismatches fail.
    printf 'benchmark/typelisp/arith_loop\t437500077\n' > "$SELF_TEST_DIR/tl-base.tsv"
    printf 'benchmark/typelisp/arith_loop\t437500077\n' > "$SELF_TEST_DIR/tl-exact.tsv"
    printf 'benchmark/typelisp/arith_loop\t437500076\n' > "$SELF_TEST_DIR/tl-improved.tsv"
    printf 'benchmark/typelisp/arith_loop\t437500078\n' > "$SELF_TEST_DIR/tl-plus1.tsv"
    : > "$SELF_TEST_DIR/tl-missing.tsv"
    printf 'benchmark/typelisp/arith_loop\t437500077\nbenchmark/typelisp/new_case\t999\n' > "$SELF_TEST_DIR/tl-with-new.tsv"

    self_test_tl_case exact "$SELF_TEST_DIR/tl-base.tsv" "$SELF_TEST_DIR/tl-exact.tsv" arith_loop "| ok" 0 || _st_status=1
    self_test_tl_case improved "$SELF_TEST_DIR/tl-base.tsv" "$SELF_TEST_DIR/tl-improved.tsv" arith_loop "| IMPROVEMENT" 0 || _st_status=1
    self_test_tl_case plus1-informational "$SELF_TEST_DIR/tl-base.tsv" "$SELF_TEST_DIR/tl-plus1.tsv" arith_loop "| INCREASE" 0 || _st_status=1
    self_test_tl_case new-allowed "$SELF_TEST_DIR/tl-base.tsv" "$SELF_TEST_DIR/tl-with-new.tsv" "arith_loop,new_case" "| new-benchmark" 0 || _st_status=1
    self_test_tl_case missing-current-fail "$SELF_TEST_DIR/tl-base.tsv" "$SELF_TEST_DIR/tl-missing.tsv" arith_loop "| missing-current" 1 || _st_status=1
    self_test_tl_case extra-current-fail "$SELF_TEST_DIR/tl-base.tsv" "$SELF_TEST_DIR/tl-with-new.tsv" arith_loop "| extra-current" 1 || _st_status=1

    # 2. Record validation & provenance checks.
    _st_sha=aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
    _st_tree=bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb
    cat > "$SELF_TEST_DIR/rec-good.tsv" <<EOF
schema	$INSN_REF_SCHEMA
commit	$_st_sha
tree	$_st_tree
role	reference
authority	hosted
procedure	cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
compiler_sha256	dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd
compiler_commit	$_st_sha
key.image_os	ubuntu24
key.valgrind	valgrind-3.22.0
key.as	GNU assembler 2.42
key.ld	GNU ld 2.42
key.arch	X64
info.image_version	20260101
info.cpu	TestCPU
run.repository	JoNil/typelisp
run.id	100
run.attempt	1
run.workflow_ref	JoNil/typelisp/$SC_REFERENCE_WORKFLOW@refs/heads/main
run.event	push
benchmark/typelisp/arith_loop	1000
EOF
    if ! insn_reference_record_check "$SELF_TEST_DIR/rec-good.tsv" "$SELF_TEST_DIR/rec-good.tsv" \
        JoNil/typelisp 100 1 "$_st_sha" reference >/dev/null; then
        echo "self-test record-check: valid hosted push record rejected" >&2
        _st_status=1
    fi
    sed 's/^run.event\tpush$/run.event\tpull_request/' "$SELF_TEST_DIR/rec-good.tsv" > "$SELF_TEST_DIR/rec-pr.tsv"
    if insn_reference_record_check "$SELF_TEST_DIR/rec-pr.tsv" "$SELF_TEST_DIR/rec-good.tsv" \
        JoNil/typelisp 100 1 "$_st_sha" reference >/dev/null 2>&1; then
        echo "self-test record-check: pull_request record accepted as reference" >&2
        _st_status=1
    fi
    sed 's/^key.valgrind\tvalgrind-3.22.0$/key.valgrind\tvalgrind-3.23.0/' "$SELF_TEST_DIR/rec-good.tsv" > "$SELF_TEST_DIR/rec-diff.tsv"
    if insn_records_comparable "$SELF_TEST_DIR/rec-good.tsv" "$SELF_TEST_DIR/rec-diff.tsv" >/dev/null 2>&1; then
        echo "self-test comparable: differing valgrind versions compared equal" >&2
        _st_status=1
    fi

    # 3. finalize-ci: walks to nearest published ancestor without sleeping,
    #    never fails on +1 Ir, and exits 0 when no reference exists.
    (
        _fi_repo="$SELF_TEST_DIR/fi-repo"
        mkdir -p "$_fi_repo"
        cd "$_fi_repo"
        git init -q -b main
        printf 'a\n' > f.txt
        git add f.txt
        git -c user.name=t -c user.email=t@t commit -q -m a0
        _fi_a0=$(git rev-parse HEAD)
        _fi_a0_tree=$(git rev-parse 'HEAD^{tree}')
        printf 'b\n' > f.txt
        git add f.txt
        git -c user.name=t -c user.email=t@t commit -q -m b1
        _fi_b1=$(git rev-parse HEAD)
        git checkout -q -b pr "$_fi_a0"
        printf 'p\n' > p.txt
        git add p.txt
        git -c user.name=t -c user.email=t@t commit -q -m pr
        _fi_pr=$(git rev-parse HEAD)
        git checkout -q "$_fi_b1"
        git -c user.name=t -c user.email=t@t merge -q --no-ff "$_fi_pr" -m merge
        _fi_t=$(git rev-parse HEAD)

        GITHUB_ACTIONS=true
        GITHUB_REPOSITORY=test/repo
        GITHUB_SHA=$_fi_t
        GH_TOKEN=fake
        INSN_ANCESTOR_WALK_LIMIT=5

        _fi_write_rec() {
            cat > "$1" <<EOF
schema	$INSN_REF_SCHEMA
commit	$2
tree	$3
role	$5
authority	hosted
procedure	cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
compiler_sha256	dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd
compiler_commit	$2
key.image_os	ubuntu24
key.valgrind	valgrind-3.22.0
key.as	GNU assembler 2.42
key.ld	GNU ld 2.42
key.arch	X64
info.image_version	20260101
info.cpu	TestCPU
run.repository	test/repo
run.id	$4
run.attempt	1
run.workflow_ref	test/repo/$SC_REFERENCE_WORKFLOW@refs/heads/main
run.event	push
benchmark/typelisp/arith_loop	$6
EOF
        }
        sleep() { echo "unexpected sleep in finalize-ci" >&2; exit 1; }
        _fi_mode=ancestor
        insn_api() {
            case "$1" in
                "repos/test/repo/actions/workflows/"*"head_sha=$_fi_b1"*)
                    printf '{"workflow_runs":[]}\n' > "$2"
                    return 0
                    ;;
                "repos/test/repo/actions/workflows/"*"head_sha=$_fi_a0"*)
                    if [ "$_fi_mode" = none ]; then
                        printf '{"workflow_runs":[]}\n' > "$2"
                    else
                        printf '{"workflow_runs":[{"id":100,"run_number":1,"run_attempt":1,"status":"completed","conclusion":"success","event":"push","head_branch":"main","head_sha":"%s","path":"%s","repository":{"full_name":"test/repo"},"head_repository":{"full_name":"test/repo"}}]}\n' "$_fi_a0" "$SC_REFERENCE_WORKFLOW" > "$2"
                    fi
                    return 0
                    ;;
                "repos/test/repo/actions/runs/100/jobs"*)
                    printf '{"jobs":[{"run_attempt":1,"name":"%s","status":"completed","conclusion":"success"}]}\n' "$SC_REFERENCE_JOB_NAME" > "$2"
                    return 0
                    ;;
                "repos/test/repo/actions/runs/100/artifacts"*)
                    printf '{"artifacts":[{"id":101,"name":"%s","expired":false,"workflow_run":{"id":100}}]}\n' "$INSN_REF_ARTIFACT" > "$2"
                    return 0
                    ;;
            esac
            return 1
        }
        insn_download_artifact() {
            mkdir -p "$2"
            _fi_write_rec "$2/record.tsv" "$_fi_a0" "$_fi_a0_tree" 100 reference 1000
        }

        mkdir -p target/instruction-count-check
        _fi_write_rec target/instruction-count-check/head-meta.tsv "$_fi_t" "$(git rev-parse 'HEAD^{tree}')" 200 pr-head 1001
        printf 'benchmark/typelisp/arith_loop\t1001\n' > target/instruction-count-check/current.tsv
        printf 'suite\tinstruction-main\nbase\t%s\nreference_status\tabsent\nbenchmarks\tarith_loop\n' "$_fi_b1" > target/instruction-count-check/deferred.tsv
        insn_cmd_finalize_ci >/dev/null 2>&1 || { echo "finalize-ci failed on +1 Ir with ancestor reference" >&2; exit 1; }
        grep -qF "$_fi_a0" target/instruction-count-check/result.tsv || { echo "finalize-ci result.tsv missing ancestor commit" >&2; exit 1; }
        grep -qF "INCREASE" target/instruction-count-check/result.tsv || { echo "finalize-ci result.tsv missing INCREASE status" >&2; exit 1; }

        _fi_mode=none
        rm -f target/instruction-count-check/result.tsv
        printf 'suite\tinstruction-main\nbase\t%s\nreference_status\tabsent\nbenchmarks\tarith_loop\n' "$_fi_b1" > target/instruction-count-check/deferred.tsv
        insn_cmd_finalize_ci >/dev/null 2>&1 || { echo "finalize-ci failed when no reference exists" >&2; exit 1; }
    ) || { echo "self-test finalize-ci failed" >&2; _st_status=1; }

    rm -rf -- "$SELF_TEST_DIR"
    if [ "$_st_status" -ne 0 ]; then
        return 1
    fi
    echo "instruction-count comparison self-test passed"
}

# --- CLI dispatch -----------------------------------------------------------

case "${1:-}" in
    reference)
        shift
        insn_cmd_reference "$@"
        exit $?
        ;;
    finalize-ci)
        shift
        insn_cmd_finalize_ci "$@"
        exit $?
        ;;
esac

SUITE=instruction-main
BENCHMARKS=${TYPELISP_IR_CHECK_BENCHMARKS:-}
BENCHMARKS_SET=0
if [ "${TYPELISP_IR_CHECK_BENCHMARKS+x}" = x ]; then
    BENCHMARKS_SET=1
fi
RUNS=${TYPELISP_IR_CHECK_RUNS:-1}
JOBS=${TYPELISP_IR_CHECK_JOBS:-1}
WORKDIR=${TYPELISP_IR_CHECK_OUT:-target/instruction-count-check}
CACHED_BASE_ONLY=0
BASE_REF=
WRITE_REF=
SELF_TEST=0
SEED_ARG=

while [ "$#" -gt 0 ]; do
    case "$1" in
        --suite)
            [ "$#" -ge 2 ] || { echo "missing value for --suite" >&2; exit 2; }
            SUITE=$2
            shift 2
            ;;
        --benchmarks)
            [ "$#" -ge 2 ] || { echo "missing value for --benchmarks" >&2; exit 2; }
            BENCHMARKS=$2
            BENCHMARKS_SET=1
            shift 2
            ;;
        --runs)
            [ "$#" -ge 2 ] || { echo "missing value for --runs" >&2; exit 2; }
            RUNS=$2
            shift 2
            ;;
        --jobs)
            [ "$#" -ge 2 ] || { echo "missing value for --jobs" >&2; exit 2; }
            JOBS=$2
            shift 2
            ;;
        --output)
            [ "$#" -ge 2 ] || { echo "missing value for --output" >&2; exit 2; }
            WORKDIR=$2
            shift 2
            ;;
        --cached-base-only)
            CACHED_BASE_ONLY=1
            shift
            ;;
        --base-ref)
            [ "$#" -ge 2 ] || { echo "missing value for --base-ref" >&2; exit 2; }
            BASE_REF=$2
            shift 2
            ;;
        --write-reference)
            [ "$#" -ge 2 ] || { echo "missing value for --write-reference" >&2; exit 2; }
            WRITE_REF=$2
            shift 2
            ;;
        --benchmarks-only)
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

if [ "$SELF_TEST" -eq 1 ]; then
    self_test
    exit 0
fi

case "$SUITE" in
    instruction-main | instruction-heavy) ;;
    *) echo "--suite must be instruction-main or instruction-heavy: $SUITE" >&2; exit 2 ;;
esac
case "$RUNS" in "" | *[!0-9]* | 0) echo "--runs must be a positive integer: $RUNS" >&2; exit 2 ;; esac
case "$JOBS" in "" | *[!0-9]* | 0) echo "--jobs must be a positive integer: $JOBS" >&2; exit 2 ;; esac

if [ "$BENCHMARKS_SET" -eq 0 ]; then
    BENCHMARKS=$(benchmark_ci_case_csv "$ROOT" "$SUITE") || exit 1
fi
_discovered_cases=$(benchmark_discover_cases "$ROOT") || exit 1
benchmark_selector_validate --benchmarks "$BENCHMARKS" "$_discovered_cases" || exit 2
_gated_cases=$(all_instruction_cases_csv) || exit 1
for _early_case in $(printf '%s' "$BENCHMARKS" | tr ',' ' '); do
    case ",$_gated_cases," in
        *",$_early_case,"*) ;;
        *) fail "selected benchmark $_early_case is in neither instruction-main nor instruction-heavy" ;;
    esac
    [ -f "$ROOT/benchmarks/$_early_case/baseline.c" ] ||
        fail "selected benchmark $_early_case has bench.tl but no baseline.c"
done
case "$WORKDIR" in "" | / | . | ..) echo "unsafe --output path: $WORKDIR" >&2; exit 2 ;; esac

case "$(uname -s)" in
    Linux*) ;;
    *)
        if insn_in_actions; then
            echo "[ir-check] instruction-count measurement is Linux-only; a GitHub Actions run on $(uname -s) cannot pass it" >&2
            exit 1
        fi
        echo "[ir-check] instruction-count measurement is Linux-only; skipping on $(uname -s)"
        exit 0
        ;;
esac

if ! command -v valgrind >/dev/null 2>&1; then
    if insn_in_actions; then
        echo "[ir-check] valgrind not found: GitHub Actions never passes without it" >&2
        exit 1
    fi
    echo "[ir-check] valgrind not found; skipping instruction-count measurement"
    exit 0
fi

case "$(realpath -m -- "$WORKDIR")" in
    "$(realpath -m -- "$ROOT")/target/"*) ;;
    *) fail "--output must be inside this checkout's target/ scratch root: $WORKDIR" ;;
esac
rm -rf -- "${WORKDIR:?}"
mkdir -p "$WORKDIR"

bench_compiler "$SEED_ARG"

PREBUILT_COMPILER=${TYPELISP_IR_CHECK_COMPILER:-}
if [ -n "$PREBUILT_COMPILER" ]; then
    case "$PREBUILT_COMPILER" in /*) ;; *) PREBUILT_COMPILER="$ROOT/$PREBUILT_COMPILER" ;; esac
    [ -x "$PREBUILT_COMPILER" ] || insn_fail "TYPELISP_IR_CHECK_COMPILER is not executable: $PREBUILT_COMPILER"
    CHECK_COMPILER=$PREBUILT_COMPILER
    insn_log "measure with prebuilt stage2 compiler: $CHECK_COMPILER"
else
    . "$INSN_TOOL_DIR/lib-stage0.sh"
    build_selfhost_stage2 "$ROOT" "$COMPILER" "$WORKDIR/compiler" || exit 1
    CHECK_COMPILER=$(selfhost_stage2_path "$WORKDIR/compiler")
fi

MEASURE_OUT="$WORKDIR/measure"
CURRENT="$WORKDIR/current.tsv"
DIFF_OUT="$WORKDIR/diff.txt"

# Real benchmark correctness & Cachegrind measurement: fails if any benchmark
# fails to compile/run or diverges from its C baseline output.
insn_log "measure $SUITE ($BENCHMARKS)"
env -i PATH="$PATH" HOME="${HOME:-}" LC_ALL=C \
    scripts/measure-instruction-counts.sh \
    --runs "$RUNS" \
    --jobs "$JOBS" \
    --cases "$BENCHMARKS" \
    --output "$MEASURE_OUT" \
    --benchmarks-only \
    "$CHECK_COMPILER"

awk -F '\t' '
    BEGIN { OFS = "\t" }
    NR > 1 && $1 == "benchmark/typelisp" { print $1 "/" $2, $3 }
' "$MEASURE_OUT/summary.tsv" > "$CURRENT"

if [ -n "$WRITE_REF" ]; then
    insn_write_meta "$CHECK_COMPILER" local "$WRITE_REF"
    cat "$CURRENT" >> "$WRITE_REF"
    insn_log "wrote local TypeLisp reference: $WRITE_REF"
fi

if [ -n "$BASE_REF" ]; then
    [ -f "$BASE_REF" ] || insn_fail "missing --base-ref file: $BASE_REF"
    _br_res="$WORKDIR/result.tsv"
    printf 'metric\tbase_ir\thead_ir\tdelta\tpct\tstatus\tdeclared_max_ir\tsuite\tbase_commit\thead_commit\tbase_source\n' > "$_br_res"
    compare_tl_counts "$BASE_REF" "$CURRENT" "$BENCHMARKS" "$_br_res" "$SUITE" local local "$BASE_REF" > "$DIFF_OUT"
    cat "$DIFF_OUT"
    insn_log "informational instruction-count comparison complete against $BASE_REF"
    exit 0
fi

if insn_in_actions && [ -n "${GH_TOKEN:-}" ] && [ -n "${GITHUB_REPOSITORY:-}" ]; then
    _pr_t=$(git rev-parse HEAD)
    _pr_parents=$(git cat-file -p HEAD | sed -n 's/^parent //p')
    if [ "$(printf '%s\n' "$_pr_parents" | wc -l)" -eq 2 ]; then
        _pr_b=$(printf '%s\n' "$_pr_parents" | sed -n 1p)
        insn_write_meta "$CHECK_COMPILER" pr-head "$WORKDIR/head-meta.tsv"
        if [ "$CACHED_BASE_ONLY" -eq 1 ]; then
            INSN_API_ATTEMPTS=1
        fi
        insn_resolve_reference "$_pr_b" "$WORKDIR/head-meta.tsv" "$WORKDIR/reference-cached"
        if [ "$INSN_REF_STATUS" = ok ]; then
            cp "$WORKDIR/reference-cached/record.tsv" "$WORKDIR/base-tl.tsv"
            _pr_base_src="reference run $INSN_REF_RUN attempt $INSN_REF_ATTEMPT"
            insn_evaluate_pr_suite "$WORKDIR" "$SUITE" "$BENCHMARKS" "$_pr_b" "$_pr_t" \
                "$WORKDIR/base-tl.tsv" "$_pr_base_src" || true
            exit 0
        elif [ "$CACHED_BASE_ONLY" -eq 1 ]; then
            {
                sc_record_line suite "$SUITE"
                sc_record_line base "$_pr_b"
                sc_record_line reference_status "$INSN_REF_STATUS"
                sc_record_line benchmarks "$BENCHMARKS"
            } > "$WORKDIR/deferred.tsv"
            insn_log "deferring informational TypeLisp diff for $_pr_b ($INSN_REF_STATUS) to finalize-ci"
            exit 0
        else
            insn_log "no comparable insn-exec reference for $_pr_b ($INSN_REF_STATUS); reporting measured counts only"
        fi
    fi
fi

# Local run without --base-ref (or Actions without base reference): print the TypeLisp table.
echo "TypeLisp measured Ir (pass --write-reference FILE on base and --base-ref FILE on branch to diff locally):"
awk -F '\t' '{ printf "%s | %s\n", $1, $2 }' "$CURRENT"
insn_log "every $SUITE output matches its C baseline"
