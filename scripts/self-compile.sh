#!/usr/bin/env sh
set -eu

# self-compile.sh - informational self_compile measurement and PR delta report.
#
# self_compile/compile_cli_opt1 is the instruction count (Intel SDE) of the
# fixpoint compiler compiling src/main.tl at opt1.
#
#   measure    Measure the compiler and write target/self-compile/measurement/record.tsv.
#   check      PR CI (informational): compare the PR measurement against main's
#              nearest comparable `self-compile-reference` record without waiting
#              or failing on speedups, regressions, or missing references.
#              Writes target/self-compile/pr/result.tsv for PR cost tooling.
#   reference  Main push workflow: publish target/self-compile/reference/record.tsv.

SC_TOOL_DIR=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
ROOT=${TYPELISP_SELF_COMPILE_ROOT:-$(CDPATH= cd -- "$SC_TOOL_DIR/.." && pwd)}
cd "$ROOT"
. "$SC_TOOL_DIR/lib-self-compile.sh"

SC_API_ATTEMPTS=2
SC_RETRY_DELAY=${TYPELISP_SELF_COMPILE_RETRY_DELAY:-5}
SC_ANCESTOR_WALK_LIMIT=${TYPELISP_SELF_COMPILE_ANCESTOR_WALK_LIMIT:-10}
SC_OUT=target/self-compile
SC_GATE_RECORD=$SC_OUT/measurement/record.tsv
SC_SDE_CACHE=target/sde

usage() {
    cat <<'EOF'
usage:
  scripts/self-compile.sh measure --compiler PATH
  scripts/self-compile.sh check [--cached-base-only]  (GitHub Actions pull_request, Linux)
  scripts/self-compile.sh reference    (GitHub Actions push or dry run, Linux)

measure runs the self_compile measurement on PATH (the bootstrap fixpoint
compiler) and writes target/self-compile/measurement/record.tsv.
check compares against main's reference record informatively (never fails on
speedups, regressions, or missing references, and never waits for main).
EOF
}

sc_fail() {
    sc_log "$*"
    exit 1
}

sc_in_actions() {
    [ "${GITHUB_ACTIONS:-}" = true ]
}

sc_summary() {
    if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
        printf '%s\n' "$*" >> "$GITHUB_STEP_SUMMARY"
    fi
}

# --- identity ------------------------------------------------------------------

sc_first_line() {
    "$@" 2>/dev/null | sed -n '1{s/[[:space:]]*$//;p;}' || true
}

sc_procedure_hash() {
    for _sph_file in $SC_PROCEDURE_FILES; do
        [ -f "$_sph_file" ] || sc_fail "measurement procedure file missing: $_sph_file"
        printf '%s\t%s\n' "$_sph_file" "$(git hash-object -- "$_sph_file")"
    done | sha256sum | cut -c1-64
}

sc_cpu_model() {
    if [ -r /proc/cpuinfo ]; then
        awk -F ': *' '/^model name/ { print $2; exit }' /proc/cpuinfo
    else
        echo unknown
    fi
}

sc_authority() {
    if sc_in_actions && [ "${RUNNER_ENVIRONMENT:-}" = github-hosted ]; then
        echo hosted
    else
        echo local
    fi
}

sc_identity_lines() {
    sc_record_line key.image_os "${ImageOS:-unknown}"
    sc_record_line key.sde "$(sh scripts/fetch-sde.sh --identity) $(sed -n 's/^SDE_CHIP=//p' scripts/measure-instruction-counts.sh)"
    sc_record_line key.as "$(sc_first_line as --version)"
    sc_record_line key.ld "$(sc_first_line ld --version)"
    sc_record_line key.workspace "$(pwd -P)"
    sc_record_line key.arch "${RUNNER_ARCH:-$(uname -m)}"
    sc_record_line info.image_version "${ImageVersion:-unknown}"
    sc_record_line info.cpu "$(sc_cpu_model)"
    sc_record_line info.kernel "$(uname -r)"
    sc_record_line info.runner_environment "${RUNNER_ENVIRONMENT:-local}"
    sc_record_line authority "$(sc_authority)"
}

sc_run_lines() {
    sc_record_line run.repository "${GITHUB_REPOSITORY:-local}"
    sc_record_line run.id "${GITHUB_RUN_ID:-local}"
    sc_record_line run.attempt "${GITHUB_RUN_ATTEMPT:-local}"
    sc_record_line run.workflow_ref "${GITHUB_WORKFLOW_REF:-local}"
    sc_record_line run.event "${GITHUB_EVENT_NAME:-local}"
    sc_record_line run.job "${GITHUB_JOB:-local}"
    sc_record_line run.sha "${GITHUB_SHA:-local}"
}

# --- measure -------------------------------------------------------------------

sc_measure_into() {
    _smi_compiler=$1
    _smi_record=$2
    _smi_role=$3
    case "$(uname -s)" in
        Linux*) ;;
        *) sc_fail "self_compile is measured on Linux only" ;;
    esac
    case "$_smi_compiler" in
        /*) ;;
        *) _smi_compiler="$ROOT/$_smi_compiler" ;;
    esac
    [ -x "$_smi_compiler" ] || sc_fail "compiler is not executable: $_smi_compiler"
    grep -F 'setarch -R env -i LC_ALL=C "$SDE" "$SDE_CHIP"' scripts/measure-instruction-counts.sh >/dev/null ||
        sc_fail "the harness no longer runs SDE as recorded (env, chip, no ASLR); update the record"
    set -- --runs 1 --self-compile-only --opt-level 1 --output "$SC_HARNESS_OUTPUT"
    env -i PATH="$PATH" HOME="${HOME:-}" LC_ALL=C TYPELISP_SDE_CACHE="$SC_SDE_CACHE" \
        scripts/measure-instruction-counts.sh "$@" "$_smi_compiler" ||
        sc_fail "self_compile measurement failed"
    _smi_ir=$(awk -F '\t' '$1 == "self_compile" && $2 == "compile_cli_opt1" { print $3 }' \
        "$SC_HARNESS_OUTPUT/summary.tsv")
    sc_is_count "$_smi_ir" || sc_fail "no self_compile count in $SC_HARNESS_OUTPUT/summary.tsv"
    _smi_log="$SC_HARNESS_OUTPUT/logs/$SC_HARNESS_LOG"
    [ -s "$_smi_log" ] || sc_fail "missing count file $_smi_log"
    _smi_argv=$(sed -n 's/^cmd: //p' "$_smi_log" | sed -n 1p)
    mkdir -p "$(dirname -- "$_smi_record")"
    cp "$_smi_log" "$(dirname -- "$_smi_record")/$_smi_role.icount.out"
    [ -n "$_smi_argv" ] || sc_fail "no cmd: line in $_smi_log"
    _smi_argv_normalized=$(printf '%s\n' "$_smi_argv" | awk '{ $1 = "<compiler>"; print }')
    _smi_commit=$(git rev-parse HEAD)
    _smi_tree=$(git rev-parse 'HEAD^{tree}')
    _smi_stamp=$("$_smi_compiler" --version 2>/dev/null | awk 'NR == 1 && $1 == "typelisp" { print $2 }')
    sc_is_sha "$_smi_stamp" || sc_fail "the measured compiler reports no build commit (--version)"
    [ "$_smi_stamp" = "$_smi_commit" ] ||
        sc_fail "the measured compiler was built from $_smi_stamp, not the checkout $_smi_commit"
    mkdir -p "$(dirname -- "$_smi_record")"
    {
        sc_record_line schema "$SC_RECORD_SCHEMA"
        sc_record_line metric "$SC_METRIC"
        sc_record_line ir_count "$_smi_ir"
        sc_record_line commit "$_smi_commit"
        sc_record_line tree "$_smi_tree"
        sc_record_line role "$_smi_role"
        sc_record_line argv "$_smi_argv"
        sc_record_line argv_normalized "$_smi_argv_normalized"
        sc_record_line cwd "$(pwd -P)"
        sc_record_line env LC_ALL=C
        sc_record_line procedure "$(sc_procedure_hash)"
        sc_record_line compiler_sha256 "$(sha256sum "$_smi_compiler" | cut -c1-64)"
        sc_record_line compiler_commit "$_smi_stamp"
        sc_identity_lines
        sc_run_lines
        sc_record_line measured_at "$(date -u +%Y-%m-%dT%H:%M:%SZ)"
    } > "$_smi_record"
    sc_log "measured $SC_METRIC $_smi_ir for $_smi_commit ($_smi_role) -> $_smi_record"
}

sc_cmd_measure() {
    _scm_compiler=
    while [ "$#" -gt 0 ]; do
        case "$1" in
            --compiler)
                [ "$#" -ge 2 ] || sc_fail "missing value for --compiler"
                _scm_compiler=$2
                shift 2
                ;;
            *) usage >&2; exit 2 ;;
        esac
    done
    [ -n "$_scm_compiler" ] || { usage >&2; exit 2; }
    sc_measure_into "$_scm_compiler" "$SC_GATE_RECORD" gate
    cat "$SC_GATE_RECORD"
}

# --- reference lookup (informational, no waiting) ------------------------------

sc_resolve_reference() {
    sc_fetch_run_artifact reference "$1" "$SC_REFERENCE_JOB_NAME" "$SC_REFERENCE_ARTIFACT" "$3"
    SC_REF_STATUS=$SC_RUN_STATUS
    SC_REF_RUN=$SC_RUN_ID
    SC_REF_ATTEMPT=$SC_RUN_ATTEMPT
    [ "$SC_REF_STATUS" = ok ] || return 0
    if [ "$SC_JOB_CONCLUSION" != success ]; then
        SC_REF_STATUS=rejected
        echo "reference: job '$SC_REFERENCE_JOB_NAME' concluded $SC_JOB_CONCLUSION" >> "$3/reasons"
        return 0
    fi
    if ! _srr_prov_problems=$(sc_reference_record_provenance_check "$3/artifact/record.tsv" \
        "$GITHUB_REPOSITORY" "$SC_REF_RUN" "$SC_REF_ATTEMPT" "$1" gate); then
        SC_REF_STATUS=rejected
        printf '%s\n' "$_srr_prov_problems" | sed 's/^/reference: /' >> "$3/reasons"
        return 0
    fi
    if ! _srr_diff=$(sc_records_comparable "$2" "$3/artifact/record.tsv"); then
        SC_REF_STATUS=rejected
        printf '%s\n' "$_srr_diff" | sed 's/^/reference: identity differs: /' >> "$3/reasons"
        return 0
    fi
    cp "$3/artifact/record.tsv" "$3/record.tsv"
}

sc_api_first_parent() {
    _safp_c=$1
    _safp_out=$2
    if _safp_p=$(git rev-parse --verify -q "$_safp_c^1" 2>/dev/null) && sc_is_sha "$_safp_p"; then
        printf '%s\n' "$_safp_p"
        return 0
    fi
    sc_api "repos/$GITHUB_REPOSITORY/commits/$_safp_c" "$_safp_out" || return 1
    _safp_p=$(jq -r '.parents[0].sha // empty' "$_safp_out" 2>/dev/null || true)
    sc_is_sha "$_safp_p" || return 1
    printf '%s\n' "$_safp_p"
}

# --- informational PR check ----------------------------------------------------

sc_defer_check() {
    {
        sc_record_line base "$2"
        sc_record_line reference_status "$3"
    } > "$1/deferred.tsv"
    sc_log "deferring informational self_compile lookup for $2 ($3)"
}

sc_cmd_check() {
    _scc_cached=0
    case "$*" in
        '') ;;
        --cached-base-only) _scc_cached=1; SC_API_ATTEMPTS=1 ;;
        *) usage >&2; return 2 ;;
    esac
    if ! sc_in_actions || [ "$(uname -s)" != Linux ] || [ -z "${GITHUB_REPOSITORY:-}" ]; then
        sc_log "informational check skipped outside Linux GitHub Actions"
        return 0
    fi
    _scc_pr=${TYPELISP_SELF_COMPILE_PR_NUMBER:-}
    _scc_event_head=${TYPELISP_SELF_COMPILE_PR_HEAD:-}
    case "$_scc_pr" in
        "" | *[!0-9]*) sc_log "skipping informational check: PR number unavailable"; return 0 ;;
    esac
    sc_is_sha "$_scc_event_head" || { sc_log "skipping informational check: PR head unavailable"; return 0; }
    _scc_out=$SC_OUT/pr

    _scc_t=$(git rev-parse HEAD)
    _scc_parents=$(git cat-file -p HEAD | sed -n 's/^parent //p')
    if [ "$(printf '%s\n' "$_scc_parents" | wc -l)" -ne 2 ]; then
        sc_log "skipping informational check: HEAD $_scc_t is not a two-parent merge"
        return 0
    fi
    _scc_b=$(printf '%s\n' "$_scc_parents" | sed -n 1p)
    _scc_h=$(printf '%s\n' "$_scc_parents" | sed -n 2p)

    if ! _scc_msg=$(sc_record_validate "$SC_GATE_RECORD" gate); then
        sc_log "skipping informational check: no valid gate record ($_scc_msg)"
        return 0
    fi

    if [ -f "$_scc_out/result.tsv" ]; then
        sc_log "reusing completed informational self_compile check"
        cat "$_scc_out/result.tsv"
        return 0
    fi

    mkdir -p "$_scc_out"
    rm -f "$_scc_out/deferred.tsv"
    cp "$SC_GATE_RECORD" "$_scc_out/head.tsv"

    # Look up B once (never sleep/wait for main). If --cached-base-only and B
    # is not ready yet, defer so the post-gate step can check once more after
    # the other gates finish. In the final check, walk up to
    # SC_ANCESTOR_WALK_LIMIT first-parent commits on main to find the nearest
    # published comparable reference.
    _scc_eff_b=$_scc_b
    _scc_source=
    _scc_step=0
    _scc_cur=$_scc_b
    _scc_last_status=absent
    while :; do
        _scc_refdir="$_scc_out/reference-$_scc_step"
        sc_resolve_reference "$_scc_cur" "$_scc_out/head.tsv" "$_scc_refdir"
        _scc_last_status=$SC_REF_STATUS
        if [ "$SC_REF_STATUS" = ok ]; then
            cp "$_scc_refdir/record.tsv" "$_scc_out/base.tsv"
            _scc_eff_b=$_scc_cur
            if [ "$_scc_step" -eq 0 ]; then
                _scc_source="reference run $SC_REF_RUN attempt $SC_REF_ATTEMPT"
            else
                _scc_source="nearest reference run $SC_REF_RUN attempt $SC_REF_ATTEMPT (base +$_scc_step)"
            fi
            break
        fi
        if [ "$_scc_cached" = 1 ]; then
            sc_defer_check "$_scc_out" "$_scc_b" "$SC_REF_STATUS"
            return 0
        fi
        if [ "$_scc_step" -ge "$SC_ANCESTOR_WALK_LIMIT" ]; then
            break
        fi
        _scc_next=$(sc_api_first_parent "$_scc_cur" "$_scc_refdir/commit.json") || break
        _scc_cur=$_scc_next
        _scc_step=$((_scc_step + 1))
    done

    _scc_mt=$(sc_record_get "$_scc_out/head.tsv" ir_count)
    if [ -n "$_scc_source" ]; then
        _scc_mb=$(sc_record_get "$_scc_out/base.tsv" ir_count)
        _scc_own=$(sc_bn sub "$_scc_mt" "$_scc_mb")
        _scc_ppm=$(sc_ppm_display "$_scc_own" "$_scc_mb")
        _scc_status=informational
        {
            sc_record_line schema "$SC_RESULT_SCHEMA"
            sc_record_line pr "$_scc_pr"
            sc_record_line head "$_scc_h"
            sc_record_line merge "$_scc_t"
            sc_record_line base "$_scc_eff_b"
            if [ "$_scc_eff_b" != "$_scc_b" ]; then
                sc_record_line merge_base "$_scc_b"
            fi
            sc_record_line m_merge "$_scc_mt"
            sc_record_line m_base "$_scc_mb"
            sc_record_line base_source "$_scc_source"
            sc_record_line reference_status ok
            sc_record_line own "$_scc_own"
            sc_record_line own_ppm "$_scc_ppm"
            sc_record_line declared_ppm none
            sc_record_line status "$_scc_status"
            sc_record_line declaration_problems -
            sc_run_lines
        } > "$_scc_out/result.tsv.tmp"
        mv "$_scc_out/result.tsv.tmp" "$_scc_out/result.tsv"

        echo "[self-compile] $SC_METRIC informational delta"
        echo "[self-compile]   tested merge T $_scc_t = base B $_scc_b + head H $_scc_h"
        if [ "$_scc_eff_b" != "$_scc_b" ]; then
            echo "[self-compile]   comparison base $_scc_eff_b ($_scc_source)"
        fi
        echo "[self-compile]   M(T) $_scc_mt"
        echo "[self-compile]   M(B) $_scc_mb from $_scc_source"
        echo "[self-compile]   own cost $(sc_signed "$_scc_own") Ir ($_scc_ppm ppm); status $_scc_status"
        sc_summary "### self_compile own cost (informational)"
        sc_summary ""
        sc_summary "| | |"
        sc_summary "|---|---|"
        sc_summary "| tested merge T | \`$_scc_t\` (B \`$_scc_b\` + H \`$_scc_h\`) |"
        if [ "$_scc_eff_b" != "$_scc_b" ]; then
            sc_summary "| comparison base | \`$_scc_eff_b\` ($_scc_source) |"
        fi
        sc_summary "| M(T) | $_scc_mt |"
        sc_summary "| M(B) | $_scc_mb, $_scc_source |"
        sc_summary "| own cost | $(sc_signed "$_scc_own") Ir, $_scc_ppm ppm |"
        sc_summary "| status | $_scc_status |"
    else
        {
            sc_record_line schema "$SC_RESULT_SCHEMA"
            sc_record_line pr "$_scc_pr"
            sc_record_line head "$_scc_h"
            sc_record_line merge "$_scc_t"
            sc_record_line base "$_scc_b"
            sc_record_line m_merge "$_scc_mt"
            sc_record_line m_base -
            sc_record_line base_source "unavailable ($_scc_last_status)"
            sc_record_line reference_status "$_scc_last_status"
            sc_record_line own 0
            sc_record_line own_ppm nan
            sc_record_line declared_ppm none
            sc_record_line status no-reference
            sc_record_line declaration_problems -
            sc_run_lines
        } > "$_scc_out/result.tsv.tmp"
        mv "$_scc_out/result.tsv.tmp" "$_scc_out/result.tsv"
        sc_log "no comparable main reference found for $_scc_b within $SC_ANCESTOR_WALK_LIMIT commits ($_scc_last_status); recorded M(T) $_scc_mt as informational"
    fi
    return 0
}

# --- reference -----------------------------------------------------------------

sc_require_actions() {
    sc_in_actions || sc_fail "$1 runs in GitHub Actions only"
    case "$(uname -s)" in
        Linux*) ;;
        *) sc_fail "$1 runs on Linux only" ;;
    esac
    [ -n "${GITHUB_REPOSITORY:-}" ] || sc_fail "GITHUB_REPOSITORY is not set"
}

sc_cmd_reference() {
    sc_require_actions reference
    _scr_out=$SC_OUT/reference
    _scr_msg=$(sc_record_validate "$SC_GATE_RECORD" gate) ||
        sc_fail "no valid self_compile gate record: $_scr_msg"
    [ "$(sc_record_get "$SC_GATE_RECORD" commit)" = "$(git rev-parse HEAD)" ] ||
        sc_fail "the gate record is not of the checkout"
    [ "$(sc_record_get "$SC_GATE_RECORD" authority)" = hosted ] ||
        sc_fail "a reference must come from a GitHub-hosted runner"
    mkdir -p "$_scr_out"
    cp "$SC_GATE_RECORD" "$_scr_out/record.tsv"
    if [ "${GITHUB_EVENT_NAME:-}" = push ]; then
        _scr_problems=$(sc_reference_record_check "$_scr_out/record.tsv" "$_scr_out/record.tsv" \
            "$GITHUB_REPOSITORY" "${GITHUB_RUN_ID:-}" "${GITHUB_RUN_ATTEMPT:-}" \
            "$(git rev-parse HEAD)" gate) ||
            sc_fail "this push record would be rejected by consumers: $_scr_problems"
    else
        if sc_reference_record_check "$_scr_out/record.tsv" "$_scr_out/record.tsv" \
            "$GITHUB_REPOSITORY" "${GITHUB_RUN_ID:-}" "${GITHUB_RUN_ATTEMPT:-}" \
            "$(git rev-parse HEAD)" gate > "$_scr_out/dry-run-rejection.txt"; then
            sc_fail "a $GITHUB_EVENT_NAME record would be accepted as a reference"
        fi
        sc_log "dry run ($GITHUB_EVENT_NAME): consumers reject this record:"
        sed 's/^/  /' "$_scr_out/dry-run-rejection.txt" >&2
    fi
    sc_summary "### self_compile reference"
    sc_summary ""
    sc_summary "\`$(git rev-parse HEAD)\`: $(sc_record_get "$_scr_out/record.tsv" ir_count) Ir ($GITHUB_EVENT_NAME)"
    cat "$_scr_out/record.tsv"
}

case "${1:-}" in
    measure) shift; sc_cmd_measure "$@" ;;
    check) shift; sc_cmd_check "$@" ;;
    reference) shift; sc_cmd_reference "$@" ;;
    -h | --help) usage ;;
    *) usage >&2; exit 2 ;;
esac
