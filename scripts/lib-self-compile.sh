# lib-self-compile.sh - shared record, arithmetic, and GitHub reference helpers
# for informational self_compile and instruction-count measurements.
#
# Sourced by scripts/self-compile.sh, scripts/check-instruction-counts.sh,
# scripts/verify-self-compile-stamp-invariance.sh, and scripts/ci-lane.sh.

SC_METRIC=self_compile/compile_cli_opt1
SC_RECORD_SCHEMA=typelisp-self-compile-record/1
SC_RESULT_SCHEMA=typelisp-self-compile-result/1
SC_REFERENCE_WORKFLOW=.github/workflows/self-compile-reference.yml
SC_REFERENCE_JOB_NAME="Self-compile reference (Linux)"
# The CI job that runs linux-self-compile-measurement and uploads its record
# (checked by scripts/ci-lane.sh check).
SC_CI_JOB_NAME="CI lane linux-2"
SC_REFERENCE_ARTIFACT=self-compile-reference

# The measured invocation. Keeping this output directory preserves the `-o`
# argument byte-for-byte so counts remain comparable with main's reference.
SC_HARNESS_OUTPUT=target/instruction-count-check/measure
SC_HARNESS_LOG=self_compile-compile_cli_opt1-1.icount.out
# Harness files that define the measured command, environment, SDE release/flags,
# and count extraction.
SC_PROCEDURE_FILES="scripts/measure-instruction-counts.sh scripts/lib-benchmark.sh scripts/fetch-sde.sh"

# Reuse key and measurement identity: two measurements are subtracted only when
# every key matches. Kernel is recorded as info.kernel and not bound.
SC_COMPARABLE_KEYS="metric argv_normalized cwd env procedure key.image_os key.sde key.as key.ld key.workspace key.arch"
SC_RECORD_REQUIRED_KEYS="schema metric ir_count commit tree role argv argv_normalized cwd env procedure compiler_sha256 compiler_commit key.image_os key.as key.ld key.workspace key.arch info.image_version info.cpu authority"

sc_log() {
    printf '[self-compile] %s\n' "$*" >&2
}

# --- records --------------------------------------------------------------
# A record is a TSV of `key<TAB>value` lines.

sc_record_get() {
    awk -F '\t' -v key="$2" '
        $1 == key { print substr($0, length($1) + 2); found = 1; exit }
        END { exit found ? 0 : 1 }
    ' "$1"
}

SC_RECORD_CR=$(printf '\r')
sc_record_line() {
    _srl_value=$2
    case "$_srl_value" in
        *'	'* | *'
'* | *"$SC_RECORD_CR"*) _srl_value=$(printf '%s' "$2" | tr '\t\r\n' '   ') ;;
    esac
    printf '%s\t%s\n' "$1" "$_srl_value"
}

sc_is_sha() {
    case "$1" in
        "" | *[!0-9a-f]*) return 1 ;;
    esac
    [ "${#1}" -eq 40 ]
}

sc_is_count() {
    case "$1" in
        "" | *[!0-9]* | 0*) return 1 ;;
    esac
    [ "${#1}" -le 15 ]
}

# sc_record_validate FILE [ROLE...]
#   Structural validation; prints the first problem and fails.
SC_RECORD_AWK='
    function record_read(file, slot,    line, key, pos) {
        while ((getline line < file) > 0) {
            pos = index(line, "\t")
            key = pos ? substr(line, 1, pos - 1) : line
            if (!((slot SUBSEP key) in rec))
                rec[slot, key] = "x" (pos ? substr(line, pos + 1) : "")
        }
        close(file)
    }
    function value(slot, key) { return substr(rec[slot, key], 2) }
    function problem(message) { print "record " ARGV[1] " " message; exit 1 }
'

sc_record_validate() {
    [ -f "$1" ] || { echo "missing record $1"; return 1; }
    awk -v required="$SC_RECORD_REQUIRED_KEYS" -v schema="$SC_RECORD_SCHEMA" -v metric="$SC_METRIC" "$SC_RECORD_AWK"'
        BEGIN {
            record_read(ARGV[1], 1)
            n = split(required, keys, " ")
            for (i = 1; i <= n; i++) {
                key = keys[i]
                if (!((1 SUBSEP key) in rec)) problem("lacks " key)
                if (length(value(1, key)) == 0) problem("has an empty " key)
            }
            if (rec[1, "schema"] != "x" schema) problem("has schema " value(1, "schema") ", expected " schema)
            if (rec[1, "metric"] != "x" metric) problem("measures " value(1, "metric") ", not " metric)
            count = value(1, "ir_count")
            if (count !~ /^[1-9][0-9]*$/ || length(count) > 15) problem("has a malformed ir_count")
            for (i = 1; i <= 2; i++) {
                key = i == 1 ? "commit" : "tree"
                sha = value(1, key)
                if (length(sha) != 40 || sha ~ /[^0-9a-f]/) problem("has a malformed " key)
            }
            if (rec[1, "compiler_commit"] != rec[1, "commit"])
                problem("measured a compiler stamped " value(1, "compiler_commit") ", not its commit")
            if (ARGC > 2) {
                wants = ""
                for (i = 2; i < ARGC; i++) {
                    if (rec[1, "role"] == "x" ARGV[i]) ok = 1
                    wants = wants (i == 2 ? "" : " ") ARGV[i]
                }
                if (!ok) problem("has role " value(1, "role") ", expected one of: " wants)
            }
            exit 0
        }' "$@"
}

# sc_records_comparable A B
#   Succeeds when every identity key matches; otherwise prints differing keys.
sc_records_comparable() {
    awk -v keys="$SC_COMPARABLE_KEYS authority" "$SC_RECORD_AWK"'
        BEGIN {
            record_read(ARGV[1], 1)
            record_read(ARGV[2], 2)
            n = split(keys, names, " ")
            for (i = 1; i <= n; i++) {
                key = names[i]
                a = ((1 SUBSEP key) in rec) ? rec[1, key] : "x<missing>"
                b = ((2 SUBSEP key) in rec) ? rec[2, key] : "x<missing>"
                if (a != b || a == "xunknown" || a == "x<missing>" || a == "x") {
                    print key ": " substr(a, 2) " | " substr(b, 2)
                    bad = 1
                }
            }
            exit bad ? 1 : 0
        }' "$1" "$2"
}

# --- exact integer arithmetic ---------------------------------------------
SC_BN_AWK='
function bn_strip(a,    s) {
    s = ""
    if (substr(a, 1, 1) == "-") { s = "-"; a = substr(a, 2) }
    else if (substr(a, 1, 1) == "+") { a = substr(a, 2) }
    sub(/^0+/, "", a)
    if (a == "") return "0"
    return s a
}
function bn_neg(a) {
    a = bn_strip(a)
    if (a == "0") return a
    return substr(a, 1, 1) == "-" ? substr(a, 2) : "-" a
}
function bn_abs(a) {
    a = bn_strip(a)
    return substr(a, 1, 1) == "-" ? substr(a, 2) : a
}
function bn_cmp_mag(a, b) {
    if (length(a) != length(b)) return length(a) < length(b) ? -1 : 1
    if (a == b) return 0
    return a < b ? -1 : 1
}
function bn_cmp(a, b,    na, nb) {
    a = bn_strip(a); b = bn_strip(b)
    na = substr(a, 1, 1) == "-"; nb = substr(b, 1, 1) == "-"
    if (na && !nb) return -1
    if (!na && nb) return 1
    if (na) return -bn_cmp_mag(substr(a, 2), substr(b, 2))
    return bn_cmp_mag(a, b)
}
function bn_add_mag(a, b,    i, j, c, d, r) {
    r = ""; c = 0; i = length(a); j = length(b)
    while (i > 0 || j > 0 || c > 0) {
        d = c + (i > 0 ? substr(a, i, 1) + 0 : 0) + (j > 0 ? substr(b, j, 1) + 0 : 0)
        r = (d % 10) r; c = int(d / 10); i--; j--
    }
    return bn_strip(r)
}
function bn_sub_mag(a, b,    i, j, c, d, r) {
    r = ""; c = 0; i = length(a); j = length(b)
    while (i > 0) {
        d = substr(a, i, 1) - c - (j > 0 ? substr(b, j, 1) : 0)
        if (d < 0) { d += 10; c = 1 } else { c = 0 }
        r = d r; i--; j--
    }
    return bn_strip(r)
}
function bn_add(a, b,    na, nb, ma, mb, k, r) {
    a = bn_strip(a); b = bn_strip(b)
    na = substr(a, 1, 1) == "-"; nb = substr(b, 1, 1) == "-"
    ma = na ? substr(a, 2) : a; mb = nb ? substr(b, 2) : b
    if (na == nb) { r = bn_add_mag(ma, mb); return na ? bn_neg(r) : r }
    k = bn_cmp_mag(ma, mb)
    if (k == 0) return "0"
    if (k > 0) { r = bn_sub_mag(ma, mb); return na ? bn_neg(r) : r }
    r = bn_sub_mag(mb, ma); return nb ? bn_neg(r) : r
}
function bn_sub(a, b) { return bn_add(a, bn_neg(b)) }
'

sc_bn() {
    awk -v op="$1" -v a="$2" -v b="${3:-0}" "$SC_BN_AWK"'
        BEGIN {
            if (op == "add") print bn_add(a, b)
            else if (op == "sub") print bn_sub(a, b)
            else if (op == "cmp") print bn_cmp(a, b)
            else if (op == "abs") print bn_abs(a)
            else if (op == "neg") print bn_neg(a)
            else exit 2
        }'
}

# Display only: ppm of BASE with three decimals.
sc_ppm_display() {
    awk -v v="$1" -v base="$2" 'BEGIN { printf "%+.3f", (v * 1000000.0) / base }'
}

sc_signed() {
    case "$1" in
        -*) printf '%s' "$1" ;;
        0) printf '0' ;;
        *) printf '+%s' "$1" ;;
    esac
}

# --- reference selection ------------------------------------------------------

sc_reference_runs_state() {
    jq -ers '
        if length != 1 then error("expected one runs response") else .[0] end
        | if ((.workflow_runs | type) != "array")
            or ((.total_count | type) != "number")
            or (.total_count < (.workflow_runs | length))
            or (.total_count != (.total_count | floor))
          then error("invalid workflow runs response")
          elif .total_count == 0 then "zero"
          elif (.workflow_runs | length) > 0 then "present"
          else error("empty page with a positive workflow run count")
          end' "$1"
}

sc_select_reference_run() {
    _ssrr_result=$(jq -r --arg repo "$2" --arg sha "$3" --arg path "$SC_REFERENCE_WORKFLOW" '
        [.workflow_runs[]
         | select(.event == "push"
                  and .head_branch == "main"
                  and .head_sha == $sha
                  and .path == $path
                  and .repository.full_name == $repo
                  and .head_repository.full_name == $repo)]
        | sort_by(.run_number, .id) | last // empty
        | [(.id | tostring), (.run_attempt | tostring), .status, (.conclusion // "")]
        | @tsv' "$1") || return 1
    [ -z "$_ssrr_result" ] || printf '%s\n' "$_ssrr_result" | tr -d '\r'
}

sc_job_latest() {
    _sjl_result=$(jq -r --arg name "$2" '
        def executed(j):
            if (j | length) > 1
               and j[-1].started_at != null
               and j[-1].started_at == j[-2].started_at
               and j[-1].completed_at == j[-2].completed_at
               and j[-1].runner_name == j[-2].runner_name
            then executed(j[:-1]) else j[-1] end;
        [.jobs[] | select(.name == $name)] | sort_by(.run_attempt)
        | if length == 0 then empty else executed(.) end
        | [(.run_attempt | tostring), .status, (.conclusion // "")] | @tsv' "$1") || return 1
    [ -z "$_sjl_result" ] || printf '%s\n' "$_sjl_result" | tr -d '\r'
}

sc_select_artifact() {
    jq -r --arg name "$2" --argjson run "$3" '
        [.artifacts[] | select(.name == $name and .expired == false and .workflow_run.id == $run)]
        | sort_by(.id) | last // empty | .id | tostring' "$1" | tr -d '\r'
}

sc_same_repository() {
    [ "$1" = "$2" ] ||
        { [ "$1" = JoNil-Botta/typelisp ] && [ "$2" = JoNil/typelisp ]; }
}

sc_same_workflow_ref() {
    _sswr_repo=${1%%/.github/*}
    sc_same_repository "$_sswr_repo" "$2" &&
        [ "${1#"$_sswr_repo"}" = "/$SC_REFERENCE_WORKFLOW@refs/heads/main" ]
}

sc_reference_record_provenance_check() {
    _srrc_ref=$1
    _srrc_status=0
    _srrc_msg=$(sc_record_validate "$_srrc_ref" "$6") || { echo "$_srrc_msg"; return 1; }
    [ "$(sc_record_get "$_srrc_ref" commit)" = "$5" ] || {
        echo "record commit $(sc_record_get "$_srrc_ref" commit) is not $5"
        _srrc_status=1
    }
    [ "$(sc_record_get "$_srrc_ref" authority)" = hosted ] || {
        echo "record authority is $(sc_record_get "$_srrc_ref" authority), not hosted"
        _srrc_status=1
    }
    sc_same_repository "$(sc_record_get "$_srrc_ref" run.repository 2>/dev/null || true)" "$2" || {
        echo "record repository $(sc_record_get "$_srrc_ref" run.repository 2>/dev/null || true) is not $2"
        _srrc_status=1
    }
    [ "$(sc_record_get "$_srrc_ref" run.id 2>/dev/null || true)" = "$3" ] || {
        echo "record run $(sc_record_get "$_srrc_ref" run.id 2>/dev/null || true) is not producer run $3"
        _srrc_status=1
    }
    [ "$(sc_record_get "$_srrc_ref" run.attempt 2>/dev/null || true)" = "$4" ] || {
        echo "record attempt $(sc_record_get "$_srrc_ref" run.attempt 2>/dev/null || true) is not the producer's latest attempt $4"
        _srrc_status=1
    }
    [ "$(sc_record_get "$_srrc_ref" run.event 2>/dev/null || true)" = push ] || {
        echo "record event $(sc_record_get "$_srrc_ref" run.event 2>/dev/null || true) is not push"
        _srrc_status=1
    }
    sc_same_workflow_ref "$(sc_record_get "$_srrc_ref" run.workflow_ref 2>/dev/null || true)" "$2" || {
        echo "record workflow $(sc_record_get "$_srrc_ref" run.workflow_ref 2>/dev/null || true) is not $2/$SC_REFERENCE_WORKFLOW@refs/heads/main"
        _srrc_status=1
    }
    return "$_srrc_status"
}

sc_reference_record_check() {
    _srrc_all_status=0
    _srrc_msg=$(sc_record_validate "$1" "$7") || { echo "$_srrc_msg"; return 1; }
    sc_reference_record_provenance_check "$1" "$3" "$4" "$5" "$6" "$7" || _srrc_all_status=1
    if ! _srrc_diff=$(sc_records_comparable "$2" "$1"); then
        printf '%s\n' "$_srrc_diff" | sed 's/^/identity differs: /'
        _srrc_all_status=1
    fi
    return "$_srrc_all_status"
}

# --- GitHub API ----------------------------------------------------------------

sc_json_ok() {
    jq -e . "$1" >/dev/null 2>&1
}

sc_retry_delay_for() {
    _srdf_delay=${SC_RETRY_DELAY:-5}
    if [ "$_srdf_delay" -le 0 ]; then
        printf '0\n'
        return 0
    fi
    _srdf_cap=30
    [ "$_srdf_delay" -le "$_srdf_cap" ] || _srdf_cap=$_srdf_delay
    _srdf_i=1
    while [ "$_srdf_i" -lt "$1" ] && [ "$_srdf_delay" -lt "$_srdf_cap" ]; do
        _srdf_delay=$((_srdf_delay * 2))
        _srdf_i=$((_srdf_i + 1))
    done
    [ "$_srdf_delay" -le "$_srdf_cap" ] || _srdf_delay=$_srdf_cap
    printf '%s\n' "$_srdf_delay"
}

sc_retry_sleep() {
    _srs_delay=$(sc_retry_delay_for "$1")
    [ "$_srs_delay" -le 0 ] || sleep "$_srs_delay"
}

sc_log_stderr_tail() {
    if [ -s "$2" ]; then
        sc_log "$1 stderr (tail):"
        tail -n 20 "$2" | sed 's/^/[self-compile]   /' >&2
    fi
}

sc_api() {
    _sa_try=1
    _sa_attempts=${SC_API_ATTEMPTS:-2}
    while :; do
        if gh api -H 'Accept: application/vnd.github+json' "$1" > "$2.attempt-$_sa_try" \
            2> "$2.attempt-$_sa_try.stderr" &&
            sc_json_ok "$2.attempt-$_sa_try"; then
            cp "$2.attempt-$_sa_try" "$2"
            return 0
        fi
        sc_log "gh api $1 failed (attempt $_sa_try/$_sa_attempts)"
        sc_log_stderr_tail "gh api $1" "$2.attempt-$_sa_try.stderr"
        [ "$_sa_try" -lt "$_sa_attempts" ] || return 1
        sc_retry_sleep "$_sa_try"
        _sa_try=$((_sa_try + 1))
    done
}

sc_download_artifact() {
    [ -n "$2" ] && [ "$2" != / ] || return 1
    _sda_try=1
    _sda_attempts=${SC_API_ATTEMPTS:-2}
    while :; do
        rm -rf -- "$2" "$2.zip"
        mkdir -p "$2" || return 1
        _sda_err="$2.attempt-$_sda_try.stderr"
        if gh api -H 'Accept: application/vnd.github+json' \
            "repos/$GITHUB_REPOSITORY/actions/artifacts/$1/zip" > "$2.zip" 2> "$_sda_err" &&
            unzip -q -o "$2.zip" -d "$2" 2>> "$_sda_err"; then
            return 0
        fi
        sc_log "downloading artifact $1 failed (attempt $_sda_try/$_sda_attempts)"
        sc_log_stderr_tail "artifact $1" "$_sda_err"
        if [ "$_sda_try" -ge "$_sda_attempts" ]; then
            rm -rf -- "$2" "$2.zip"
            return 1
        fi
        sc_retry_sleep "$_sda_try"
        _sda_try=$((_sda_try + 1))
    done
}

sc_list_reference_runs() {
    sc_api "repos/$GITHUB_REPOSITORY/actions/workflows/$(basename "$SC_REFERENCE_WORKFLOW")/runs?event=push&branch=main&head_sha=$1&per_page=50" "$2" &&
        sc_reference_runs_state "$2"
}

sc_fetch_run_artifact() {
    _sfra_kind=$1
    _sfra_commit=$2
    _sfra_job=$3
    _sfra_artifact=$4
    _sfra_dest=$5
    mkdir -p "$_sfra_dest"
    : > "$_sfra_dest/reasons"
    SC_RUN_ID=
    SC_RUN_ATTEMPT=
    SC_JOB_CONCLUSION=
    if ! _sfra_runs=$(sc_list_reference_runs "$_sfra_commit" "$_sfra_dest/runs.json"); then
        SC_RUN_STATUS=api-error
        echo "$_sfra_kind: listing reference runs for $_sfra_commit failed" >> "$_sfra_dest/reasons"
        return 0
    fi
    if ! _sfra_sel=$(sc_select_reference_run "$_sfra_dest/runs.json" "$GITHUB_REPOSITORY" "$_sfra_commit"); then
        SC_RUN_STATUS=api-error
        echo "$_sfra_kind: the reference runs listing for $_sfra_commit is not valid JSON" >> "$_sfra_dest/reasons"
        return 0
    fi
    if [ -z "$_sfra_sel" ]; then
        if [ "$_sfra_runs" = zero ]; then
            SC_RUN_STATUS=absent
            echo "$_sfra_kind: no push-to-main run of $SC_REFERENCE_WORKFLOW for $_sfra_commit" >> "$_sfra_dest/reasons"
        else
            SC_RUN_STATUS=rejected
            echo "$_sfra_kind: the run listing has no matching push-to-main run for $_sfra_commit" >> "$_sfra_dest/reasons"
        fi
        return 0
    fi
    SC_RUN_ID=$(printf '%s' "$_sfra_sel" | cut -f1)
    _sfra_runstatus=$(printf '%s' "$_sfra_sel" | cut -f3)
    if ! sc_api "repos/$GITHUB_REPOSITORY/actions/runs/$SC_RUN_ID/jobs?filter=all&per_page=100" \
        "$_sfra_dest/jobs.json"; then
        SC_RUN_STATUS=api-error
        echo "$_sfra_kind: listing jobs of run $SC_RUN_ID failed" >> "$_sfra_dest/reasons"
        return 0
    fi
    if ! _sfra_jobstate=$(sc_job_latest "$_sfra_dest/jobs.json" "$_sfra_job"); then
        SC_RUN_STATUS=api-error
        echo "$_sfra_kind: the jobs listing of run $SC_RUN_ID is not valid JSON" >> "$_sfra_dest/reasons"
        return 0
    fi
    SC_RUN_ATTEMPT=$(printf '%s' "$_sfra_jobstate" | cut -f1)
    _sfra_jobstatus=$(printf '%s' "$_sfra_jobstate" | cut -f2)
    SC_JOB_CONCLUSION=$(printf '%s' "$_sfra_jobstate" | cut -f3)
    if [ -z "$_sfra_jobstate" ] && [ "$_sfra_runstatus" = completed ]; then
        SC_RUN_STATUS=rejected
        echo "$_sfra_kind: completed run $SC_RUN_ID has no job '$_sfra_job'" >> "$_sfra_dest/reasons"
        return 0
    fi
    if [ -z "$_sfra_jobstate" ] || [ "$_sfra_jobstatus" != completed ]; then
        case "$_sfra_jobstatus" in
            in_progress) SC_RUN_STATUS=in_progress ;;
            *) SC_RUN_STATUS=queued ;;
        esac
        echo "$_sfra_kind: job '$_sfra_job' of run $SC_RUN_ID is ${_sfra_jobstatus:-not started}" >> "$_sfra_dest/reasons"
        return 0
    fi
    if ! sc_api "repos/$GITHUB_REPOSITORY/actions/runs/$SC_RUN_ID/artifacts?name=$_sfra_artifact&per_page=100" \
        "$_sfra_dest/artifacts.json"; then
        SC_RUN_STATUS=api-error
        echo "$_sfra_kind: listing artifacts of run $SC_RUN_ID failed" >> "$_sfra_dest/reasons"
        return 0
    fi
    if ! jq -e '.artifacts | type == "array"' "$_sfra_dest/artifacts.json" >/dev/null 2>&1; then
        SC_RUN_STATUS=api-error
        echo "$_sfra_kind: the artifacts listing of run $SC_RUN_ID is not valid JSON" >> "$_sfra_dest/reasons"
        return 0
    fi
    _sfra_id=$(sc_select_artifact "$_sfra_dest/artifacts.json" "$_sfra_artifact" "$SC_RUN_ID")
    if [ -z "$_sfra_id" ]; then
        SC_RUN_STATUS=rejected
        echo "$_sfra_kind: run $SC_RUN_ID has no unexpired $_sfra_artifact artifact" >> "$_sfra_dest/reasons"
        return 0
    fi
    if ! sc_download_artifact "$_sfra_id" "$_sfra_dest/artifact"; then
        SC_RUN_STATUS=api-error
        echo "$_sfra_kind: downloading $_sfra_artifact from run $SC_RUN_ID failed" >> "$_sfra_dest/reasons"
        return 0
    fi
    SC_RUN_STATUS=ok
}
