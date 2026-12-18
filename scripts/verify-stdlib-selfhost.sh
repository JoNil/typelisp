#!/usr/bin/env bash
# verify-stdlib-selfhost.sh — prove the canonical stdlib witness programs are
# accepted (or correctly rejected) by the SELFHOST compiler frontend
# (selfhost cli `check`: parse + typecheck via the selfhost
# parser/typechecker), complementing scripts/verify-stdlib.sh which drives the
# same witnesses through the full self-hosted compiler.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"

HOST_OS=linux
HOST_TARGET=linux-x86_64
case "$(uname -s)" in
    Linux*)
        HOST_OS=linux
        HOST_TARGET=linux-x86_64
        ;;
    MINGW* | MSYS* | CYGWIN*)
        HOST_OS=windows
        HOST_TARGET=windows-x86_64
        ;;
esac
. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-stdlib-check.sh"
gate_compiler
case "$COMPILER" in
    *.exe) ;;
    *) [ "$HOST_OS" = windows ] && COMPILER="$COMPILER.exe" ;;
esac
gate_require_compiler
BOUNDED_POOL_LABEL=stdlib-selfhost
. "$ROOT/scripts/lib-bounded-pool.sh"

STDLIB_SELFHOST_WORKERS=${TYPELISP_STDLIB_SELFHOST_WORKERS:-4}
case "$STDLIB_SELFHOST_WORKERS" in
    1 | 2 | 3 | 4 | 5 | 6 | 7 | 8) ;;
    *)
        echo "invalid TYPELISP_STDLIB_SELFHOST_WORKERS: $STDLIB_SELFHOST_WORKERS (expected 1-8)" >&2
        exit 2
        ;;
esac
STDLIB_SELFHOST_BUDGET_MIB=3584
STDLIB_SELFHOST_JOB_CAP_MIB=896
# Negative witness expectations are loaded from the shared table
# scripts/stdlib-check-expectations.tsv. Every other witness under
# stdlib/tests/ must be accepted (parse + typecheck clean).

# Each witness is checked once in a sharded `check --batch` stream (each entry
# tears down its own arena and resets compiler state). A crash is a real
# compiler bug, not a flake — do not retry it (see the no-retry policy in
# scripts/ci-verify.sh).

WORKDIR="$ROOT/target/stdlib-selfhost-verify"
rm -rf "$WORKDIR"
mkdir -p "$WORKDIR/jobs"

JOBS_DIR="$WORKDIR/jobs"
BATCH_META="$WORKDIR/witnesses.meta"
TEST_CFG_LIST="$JOBS_DIR/test-cfg.list"
TEST_CFG_META="$JOBS_DIR/test-cfg.meta"
POOL_DIR="$WORKDIR/pool"
POOL_QUEUE="$WORKDIR/pool.queue"
: > "$BATCH_META"
: > "$TEST_CFG_LIST"
: > "$TEST_CFG_META"
: > "$POOL_QUEUE"

TAB=$(printf '\t')
CHECK_EXPECTATIONS="$WORKDIR/stdlib-check-expectations.tsv"
WITNESS_ROWS="$WORKDIR/witnesses.rows.tsv"
stdlib_check_load_tsv "$ROOT/scripts/stdlib-check-expectations.tsv" > "$CHECK_EXPECTATIONS"
while IFS="$TAB" read -r _tsv_path _tsv_status _tsv_expect; do
    if [ ! -f "$_tsv_path" ]; then
        echo "verify-stdlib-selfhost: TSV expectation fixture is missing: $_tsv_path" >&2
        exit 1
    fi
done < "$CHECK_EXPECTATIONS"

find stdlib/tests -type f -name '*.tl' | sort | awk -F '\t' -v tsv="$CHECK_EXPECTATIONS" '
    BEGIN {
        while ((getline line < tsv) > 0) {
            split(line, f, "\t")
            status[f[1]] = f[2]
            needle[f[1]] = f[3]
        }
        close(tsv)
    }
    {
        if ($0 in status) {
            print $0 "\t" status[$0] "\t" needle[$0]
        } else {
            print $0 "\tpass\t-"
        }
    }
' > "$WITNESS_ROWS"

checked=0
normal_count=0
test_cfg_count=0
while IFS="$TAB" read -r witness status expect; do
    [ -n "$witness" ] || continue
    checked=$((checked + 1))
    if gate_stdlib_needs_test_cfg "$witness"; then
        test_cfg_count=$((test_cfg_count + 1))
        printf '%s\n' "$witness" >> "$TEST_CFG_LIST"
        printf '%s\t%s\t%s\n' "$witness" "$status" "$expect" >> "$TEST_CFG_META"
        continue
    fi
    normal_count=$((normal_count + 1))
    printf '%s\t%s\t%s\n' "$witness" "$status" "$expect" >> "$BATCH_META"
done < "$WITNESS_ROWS"

if [ "$checked" -eq 0 ]; then
    echo "verify-stdlib-selfhost: no stdlib/tests/**/*.tl witnesses found" >&2
    exit 1
fi

shard_count="$STDLIB_SELFHOST_WORKERS"
if [ "$normal_count" -gt 0 ]; then
    if [ "$shard_count" -gt "$normal_count" ]; then
        shard_count="$normal_count"
    fi
    awk -F '\t' -v shards="$shard_count" -v dir="$JOBS_DIR" -v queue="$POOL_QUEUE" -v cap="$STDLIB_SELFHOST_JOB_CAP_MIB" '
        {
            bucket = ((NR - 1) % shards) + 1
            job = sprintf("shard-%02d", bucket)
            if (!seen[bucket]++) {
                order[++n] = job
            }
            print $1 >> (dir "/" job ".list")
            print $0 >> (dir "/" job ".meta")
        }
        END {
            for (i = 1; i <= n; i++) {
                close(dir "/" order[i] ".list")
                close(dir "/" order[i] ".meta")
                print order[i] "|" cap >> queue
            }
        }
    ' "$BATCH_META"
fi
if [ "$test_cfg_count" -gt 0 ]; then
    printf 'test-cfg|%s\n' "$STDLIB_SELFHOST_JOB_CAP_MIB" >> "$POOL_QUEUE"
fi

bounded_pool_run_job() {
    _job=$1
    _list="$JOBS_DIR/$_job.list"
    _meta="$JOBS_DIR/$_job.meta"
    _out="$JOBS_DIR/$_job.stdout"
    _err="$JOBS_DIR/$_job.stderr"
    _report_out="$JOBS_DIR/$_job.report.stdout"
    _report_err="$JOBS_DIR/$_job.report.stderr"
    _status_file="$JOBS_DIR/$_job.status"
    _list_host="$_list"
    if [ "$HOST_OS" = windows ] && command -v cygpath >/dev/null 2>&1; then
        _list_host="$(cygpath -m "$_list")"
    fi
    if [ "$_job" = test-cfg ]; then
        if "$COMPILER" check --batch "$_list_host" \
            --target "$HOST_TARGET" \
            --stdlib-root stdlib \
            --no-prebuilt-stdlib \
            --cfg test \
            < /dev/null > "$_out" 2> "$_err"; then
            _batch_rc=0
        else
            _batch_rc=$?
        fi
    else
        if "$COMPILER" check --batch "$_list_host" \
            --target "$HOST_TARGET" \
            --stdlib-root stdlib \
            < /dev/null > "$_out" 2> "$_err"; then
            _batch_rc=0
        else
            _batch_rc=$?
        fi
    fi
    : > "$_report_out"
    : > "$_report_err"
    if [ "$_batch_rc" -ne 0 ] || [ -s "$_err" ]; then
        {
            echo "verify-stdlib-selfhost: $_job check --batch failed (rc=$_batch_rc)"
            if [ -s "$_err" ]; then
                sed 's/^/  /' "$_err" || true
            fi
        } > "$_report_err"
        printf '%s\n' "1" > "$_status_file"
        return 0
    fi
    if stdlib_check_validate_batch "$_meta" "$_out" "$_job" selfhost > "$_report_out" 2> "$_report_err"; then
        wc -l < "$_meta" | tr -d ' ' > "$JOBS_DIR/$_job.checked"
        printf '%s\n' "0" > "$_status_file"
    else
        printf '%s\n' "1" > "$_status_file"
    fi
    return 0
}

bounded_pool_init "$POOL_DIR" "$STDLIB_SELFHOST_BUDGET_MIB" "$POOL_QUEUE" || exit 1
bounded_pool_start "$POOL_DIR" "$STDLIB_SELFHOST_WORKERS"
bounded_pool_join "$POOL_DIR" || exit 1

fail=0
verified=0
while IFS='|' read -r _qjob _qcap; do
    [ -n "$_qjob" ] || continue
    [ ! -s "$JOBS_DIR/$_qjob.report.stdout" ] || cat "$JOBS_DIR/$_qjob.report.stdout"
    [ ! -s "$JOBS_DIR/$_qjob.report.stderr" ] || cat "$JOBS_DIR/$_qjob.report.stderr" >&2
    read -r _jstatus < "$JOBS_DIR/$_qjob.status"
    if [ "$_jstatus" -ne 0 ]; then
        fail=1
    else
        read -r _jcount < "$JOBS_DIR/$_qjob.checked"
        verified=$((verified + _jcount))
    fi
done < "$POOL_QUEUE"

if [ "$fail" -ne 0 ] || [ "$verified" -ne "$checked" ]; then
    if [ "$fail" -eq 0 ] && [ "$verified" -ne "$checked" ]; then
        echo "verify-stdlib-selfhost: verified $verified of $checked witnesses" >&2
    fi
    echo "verify-stdlib-selfhost: FAILED" >&2
    exit 1
fi
echo "verify-stdlib-selfhost: $checked stdlib witnesses verified through the selfhost frontend"
