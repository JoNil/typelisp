#!/usr/bin/env sh
set -eu

# verify-safety-corpus.sh - safe-code contract corpus.
#
# The manifest pairs small TypeLisp fixtures with check/run expectations for the
# SPEC.md "Safe code: no undefined behavior" table.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

. "$ROOT/scripts/lib-linux-entry.sh"
. "$ROOT/scripts/lib-source-location.sh"
. "$ROOT/scripts/lib-manifest.sh"
BOUNDED_POOL_LABEL=safety-corpus
. "$ROOT/scripts/lib-ci-gate-runner.sh"
. "$ROOT/scripts/lib-ci-timing.sh"

HOST_OS=linux
case "$(uname -s)" in
    Linux*) HOST_OS=linux ;;
    MINGW* | MSYS* | CYGWIN*) HOST_OS=windows ;;
    *)
        echo "safety corpus verification is unsupported on this host" >&2
        exit 1
        ;;
esac

GATE_FAIL_PREFIX='FAIL: '
. "$ROOT/scripts/lib-gate.sh"

[ "$#" -eq 0 ] || fail "usage: scripts/verify-safety-corpus.sh"

SAFETY_WORKERS=${TYPELISP_SAFETY_WORKERS:-4}
case "$SAFETY_WORKERS" in
    1 | 2 | 3 | 4 | 5 | 6 | 7 | 8) ;;
    *) fail "invalid TYPELISP_SAFETY_WORKERS: $SAFETY_WORKERS (expected 1-8)" ;;
esac
if [ "${TYPELISP_SAFETY_WORKERS+x}" != x ] && [ "${BOOTSTRAP_JOBS:-}" = 1 ]; then
    SAFETY_WORKERS=1
fi
SAFETY_CHECK_CHUNK_SIZE=${TYPELISP_SAFETY_CHECK_CHUNK_SIZE:-128}
SAFETY_RUN_CHUNK_SIZE=${TYPELISP_SAFETY_RUN_CHUNK_SIZE:-24}
SAFETY_JOB_CAP_MIB=448
SAFETY_POOL_BUDGET_MIB=$((SAFETY_WORKERS * SAFETY_JOB_CAP_MIB))

prepare_tools() {
    gate_compiler
    gate_compiler_absolute
    gate_require_compiler
    "$COMPILER" inspect embedded:stdlib.tlci > "$WORKDIR/embedded-stdlib.inspect" ||
        fail "cannot inspect the compiler's embedded stdlib TLCI image"
    grep -Eq '^image-classification: code-bearing[[:space:]]*$' "$WORKDIR/embedded-stdlib.inspect" ||
        fail "the safety corpus requires a code-bearing embedded stdlib TLCI image"
    # Run jobs fork from this shell and inherit the resolved archive path.
    stdlib_archive_resolve_triple "$STDLIB_ARCHIVE_TRIPLE" "$COMPILER"
    if [ "$HOST_OS" = linux ]; then
        RUNNER_AS=$(command -v as) || fail "missing assembler: as"
        RUNNER_LD=$(command -v ld) || fail "missing linker: ld"
    else
        RUNNER_AS=$COMPILER
        RUNNER_LD=$(command -v lld-link) || fail "missing linker: lld-link"
    fi
    RUNNER_AS=$(ci_gate_runner_tool "$RUNNER_AS") || fail "cannot resolve assembler path"
    RUNNER_LD=$(ci_gate_runner_tool "$RUNNER_LD") || fail "cannot resolve linker path"
    RUNNER_ARCHIVE=$(ci_gate_runner_path "$STDLIB_ARCHIVE_PATH") || fail "cannot resolve archive path"
    RUNNER_MANIFEST=$(ci_gate_runner_manifest "$WORKDIR/manifest") || fail "cannot write the default manifest"
    ci_timing_run native-runner build ci_gate_runner_build || fail "cannot build native gate runner"
}

MANIFEST=${TYPELISP_SAFETY_MANIFEST:-tests/safety/manifest.d}
if [ ! -d "$MANIFEST" ]; then
    echo "safety corpus manifest directory does not exist: $MANIFEST" >&2
    exit 1
fi

default_workdir=target/safety-corpus-verify
WORKDIR=${TYPELISP_SAFETY_WORKDIR:-$default_workdir}
rm -rf "$WORKDIR"
mkdir -p "$WORKDIR"
NORMALIZED_MANIFEST="$WORKDIR/manifest.normalized"
manifest_concat_dir "$MANIFEST" > "$NORMALIZED_MANIFEST"

BUILD_TARGET=linux-x86_64
TARGET_CFG_ARGS="--cfg linux --cfg unix --cfg target-linux --cfg os-linux"
if [ "$HOST_OS" = windows ]; then
    BUILD_TARGET=windows-x86_64
    TARGET_CFG_ARGS="--cfg windows --cfg target-windows --cfg os-windows"
fi

STDLIB_ARCHIVE_TRIPLE=x86_64-unknown-linux-gnu
[ "$HOST_OS" != windows ] || STDLIB_ARCHIVE_TRIPLE=x86_64-pc-windows-msvc
case "$WORKDIR" in
    /*) WORKDIR_ABS=$WORKDIR ;;
    *) WORKDIR_ABS=$ROOT/$WORKDIR ;;
esac

host_path() {
    if [ "$HOST_OS" = windows ] && command -v cygpath >/dev/null 2>&1; then
        cygpath -m "$1"
    else
        printf '%s\n' "$1"
    fi
}

DIAGNOSTIC_PATH_AWK='
    function rewrite_diagnostic_path(line, prefix, replacement,    slashed, search, at, next_byte, result) {
        slashed = line
        gsub(/\\/, "/", slashed)
        search = slashed
        if (prefix ~ /^[A-Za-z]:\//) {
            prefix = tolower(prefix)
            search = tolower(search)
        }
        while ((at = index(search, prefix)) > 0) {
            next_byte = at + length(prefix)
            match(substr(slashed, next_byte), /^[[:alnum:]_./-]*/)
            result = result substr(line, 1, at - 1) replacement substr(slashed, next_byte, RLENGTH)
            next_byte += RLENGTH
            line = substr(line, next_byte)
            slashed = substr(slashed, next_byte)
            search = substr(search, next_byte)
        }
        return result line
    }
    function normalize_diagnostic_paths(line) {
        if (line ~ /^  --> /) gsub(/\\/, "/", line)
        if (work_root != "") {
            line = rewrite_diagnostic_path(line, work_root "/source-only-stdlib/", "stdlib/")
            line = rewrite_diagnostic_path(line, work_root "/source-stdlib-cwd/stdlib/", "stdlib/")
            line = rewrite_diagnostic_path(line, work_root "/fixtures/tests/integration/", "tests/integration/")
        }
        if (repo_root != "") line = rewrite_diagnostic_path(line, repo_root "/", "")
        return line
    }
'

assert_contains() {
    file=$1
    needle=$2
    if ! grep -F -- "$needle" "$file" >/dev/null; then
        echo "expected substring: $needle" >&2
        echo "actual output:" >&2
        sed 's/^/  /' "$file" >&2 || true
        return 1
    fi
}

# An expected rejection is a normal checker exit with a structured diagnostic
# for the intended operation. In particular, a diagnostic followed by a signal
# is a compiler failure, not evidence that the checker rejected safely.
classify_check_status() {
    case "$1" in
        0|1) echo normal ;;
        124|125|126|127|130|137|143) echo infrastructure-resource-failure ;;
        *)
            if [ "$1" -gt 128 ]; then
                echo compiler-crash
            else
                echo infrastructure-resource-failure
            fi ;;
    esac
}

# Single-pass CRLF-safe classifier for one `typelisp check --batch` stream.
# Meta rows are `row_order|case_id|mode|source|diagnostic_source|stderr_contains`.
# Duplicate `source` meta rows share one batch entry in first-seen source order;
# every meta row is still evaluated independently against that entry's output.
# Each entry in BATCH_OUT is framed by line counts:
#   CHECK_BATCH_ENTRY|<index>|<status>|<out_lines>|<err_lines>|<path>
# followed by exact <out_lines> stdout lines and <err_lines> stderr lines,
# terminated by `CHECK_BATCH_END|<count>`.
classify_check_batch_stream() {
    _ccb_meta=$1
    _ccb_out=$2
    _ccb_err=$3
    _ccb_rc=$4
    _ccb_route=$5
    _ccb_rej=$6
    _ccb_label=$7
    _ccb_parity=${8:-}
    _ccb_checked=${9:-}

    _ccb_status=$(classify_check_status "$_ccb_rc")
    if [ "$_ccb_status" != normal ]; then
        show_stream_if_nonempty stderr "$_ccb_err"
        echo "FAIL: batch chunk $_ccb_label $_ccb_status (exit $_ccb_rc)" >&2
        return 1
    fi
    if [ "$_ccb_rc" -ne 0 ]; then
        show_stream_if_nonempty stdout "$_ccb_out"
        show_stream_if_nonempty stderr "$_ccb_err"
        echo "FAIL: batch chunk $_ccb_label check --batch failed with exit $_ccb_rc" >&2
        return 1
    fi
    if [ -s "$_ccb_err" ]; then
        show_stream_if_nonempty stderr "$_ccb_err"
        echo "FAIL: batch chunk $_ccb_label emitted unexpected batch stderr" >&2
        return 1
    fi

    : > "$_ccb_rej"
    if [ -n "$_ccb_parity" ]; then
        : > "$_ccb_parity"
    fi
    awk -v meta_file="$_ccb_meta" \
        -v route="$_ccb_route" \
        -v rej_file="$_ccb_rej" \
        -v parity_file="$_ccb_parity" \
        -v checked_file="$_ccb_checked" \
        -v label="$_ccb_label" \
        -v repo_root="${ROOT_HOST:-}" \
        -v work_root="${WORKDIR_HOST:-}" "$DIAGNOSTIC_PATH_AWK"'
        function fail_entry(msg, out_n, err_n,    k) {
            if (rej_file != "") close(rej_file)
            if (out_n > 0) {
                print "stdout:" > "/dev/stderr"
                for (k = 1; k <= out_n; k++) print "  " out_buf[k] > "/dev/stderr"
            }
            if (err_n > 0) {
                print "stderr:" > "/dev/stderr"
                for (k = 1; k <= err_n; k++) print "  " err_buf[k] > "/dev/stderr"
            }
            print "FAIL: " msg > "/dev/stderr"
            failed = 1
            exit 1
        }
        function classify_status(c) {
            if (c == 0 || c == 1) return "normal"
            if (c == 124 || c == 125 || c == 126 || c == 127 || c == 130 || c == 137 || c == 143)
                return "infrastructure-resource-failure"
            if (c > 128) return "compiler-crash"
            return "infrastructure-resource-failure"
        }
        function same_path(actual, expected) {
            return actual == expected ||
                (length(actual) > length(expected) &&
                 substr(actual, length(actual) - length(expected)) == "/" expected)
        }
        function diag_finish() {
            if (d_is_error && !d_primary) d_malformed = 1
            if (d_is_error && d_intended && d_located) d_matched = 1
        }
        function classify_rejection(code, out_n, err_n, diag_src, needle,    k, line, loc, path, st) {
            st = classify_status(code)
            if (st != "normal") return st
            if (code == 0) return "accepted-invalid"
            if (out_n > 0) return "malformed-output"
            d_header = 0
            d_is_error = 0
            d_primary = 0
            d_located = 0
            d_intended = 0
            d_matched = 0
            d_malformed = 0
            d_wrong = 0
            for (k = 1; k <= err_n; k++) {
                line = err_buf[k]
                if (index(line, "__tl_tc_") > 0) d_wrong = 1
                if (line ~ /^(error|warning|note)(\[[A-Z][0-9]+\])?: /) {
                    diag_finish()
                    d_header = 1
                    d_is_error = (line ~ /^error(\[E[0-9][0-9][0-9][0-9]\])?: /)
                    if (line ~ /^error/ && !d_is_error) d_malformed = 1
                    d_primary = 0
                    d_located = 0
                    d_intended = (index(line, needle) > 0)
                    if (line ~ /^error\[E0[12]00\]: /) d_wrong = 1
                } else if (line ~ /^  --> /) {
                    if (!d_header) d_malformed = 1
                    loc = substr(line, 7)
                    gsub(/\\/, "/", loc)
                    if (loc !~ /:[1-9][0-9]*:[1-9][0-9]*$/) d_malformed = 1
                    if (d_primary && needle ~ /:[1-9][0-9]*:[1-9][0-9]*$/ && same_path(loc, needle))
                        d_intended = 1
                    if (!d_primary) {
                        d_primary = 1
                        path = loc
                        if (diag_src !~ /:[1-9][0-9]*:[1-9][0-9]*$/)
                            sub(/:[0-9]+:[0-9]+$/, "", path)
                        d_located = same_path(path, diag_src)
                    }
                } else if (line ~ /^   = (help|note|label): /) {
                    if (!d_header) d_malformed = 1
                    if (index(line, needle) > 0) d_intended = 1
                } else if (line ~ /^ *([0-9]+ )?\|/) {
                    if (!d_header) d_malformed = 1
                } else if (line ~ /^$/) {
                    continue
                } else {
                    d_malformed = 1
                }
            }
            diag_finish()
            if (d_malformed) return "malformed-output"
            if (d_wrong || !d_matched) return "wrong-diagnostic"
            return "rejected-invalid"
        }
        function check_decoded(case_label, err_n, out_n,    k) {
            for (k = 1; k <= err_n; k++) {
                if (index(err_buf[k], "error[E0200]") > 0)
                    fail_entry(case_label " regressed to generic E0200; assign a specific code or update the taxonomy", out_n, err_n)
                if (index(err_buf[k], "error[E0100]") > 0)
                    fail_entry(case_label " regressed to generic E0100; assign a specific code or update the taxonomy", out_n, err_n)
                if (index(err_buf[k], "__tl_tc_") > 0)
                    fail_entry(case_label " rendered an internal typecheck error transport instead of decoding it", out_n, err_n)
            }
        }
        # Arena brands have per-compilation IDs. Preserve kinds and equality by
        # numbering on first use.
        function normalize_diagnostic_ids(line,    pattern, id, kind, normalized) {
            pattern = "arena-brand/(ordinary|atomic)#[0-9]+"
            while (match(line, pattern)) {
                id = substr(line, RSTART, RLENGTH)
                kind = id
                sub(/#[0-9]+$/, "#", kind)
                if (!(id in diagnostic_ids)) diagnostic_ids[id] = ++diagnostic_id_count
                normalized = normalized substr(line, 1, RSTART - 1) kind diagnostic_ids[id]
                line = substr(line, RSTART + RLENGTH)
            }
            return normalized line
        }
        BEGIN {
            total = 0
            n_entries = 0
            while ((getline mline < meta_file) > 0) {
                sub(/\r$/, "", mline)
                n = split(mline, f, "|")
                if (n < 6) {
                    print "FAIL: malformed batch meta row in " label > "/dev/stderr"
                    failed = 1
                    exit 1
                }
                m_order[total] = f[1]
                m_id[total] = f[2]
                m_mode[total] = f[3]
                m_src[total] = f[4]
                m_diag[total] = f[5]
                gsub(/\\/, "/", m_diag[total])
                # Reconstruct field 6 verbatim (in case stderr needle ever had more fields)
                needle_text = f[6]
                for (j = 7; j <= n; j++) needle_text = needle_text "|" f[j]
                m_needle[total] = needle_text
                if (!(m_src[total] in src_to_entry)) {
                    src_to_entry[m_src[total]] = n_entries
                    entry_src[n_entries] = m_src[total]
                    entry_row_count[n_entries] = 0
                    n_entries++
                }
                ei = src_to_entry[m_src[total]]
                entry_rows[ei, ++entry_row_count[ei]] = total
                total++
            }
            close(meta_file)
            if (total == 0) {
                print "FAIL: empty batch meta in " label > "/dev/stderr"
                failed = 1
                exit 1
            }

            for (i = 0; i < n_entries; i++) {
                if ((getline hdr) <= 0)
                    fail_entry(label " truncated before entry " i " (" entry_src[i] ")", 0, 0)
                sub(/\r$/, "", hdr)
                if (hdr !~ /^CHECK_BATCH_ENTRY\|[0-9]+\|[0-9]+\|[0-9]+\|[0-9]+\|/)
                    fail_entry(label " malformed batch header at entry " i ": " hdr, 0, 0)
                hf_n = split(hdr, hf, "|")
                if ((hf[2] + 0) != i)
                    fail_entry(label " entry index mismatch: expected " i ", got " hf[2], 0, 0)
                entry_path = hf[6]
                for (j = 7; j <= hf_n; j++) entry_path = entry_path "|" hf[j]
                gsub(/\\/, "/", entry_path)
                expected_src = entry_src[i]
                gsub(/\\/, "/", expected_src)
                if (!same_path(entry_path, expected_src))
                    fail_entry(label " entry path mismatch at entry " i ": expected " expected_src ", got " entry_path, 0, 0)
                code = hf[3] + 0
                out_n = hf[4] + 0
                err_n = hf[5] + 0
                delete out_buf
                delete err_buf
                for (k = 1; k <= out_n; k++) {
                    if ((getline line) <= 0)
                        fail_entry(entry_src[i] " truncated batch stdout", k - 1, 0)
                    sub(/\r$/, "", line)
                    out_buf[k] = line
                }
                for (k = 1; k <= err_n; k++) {
                    if ((getline line) <= 0)
                        fail_entry(entry_src[i] " truncated batch stderr", out_n, k - 1)
                    sub(/\r$/, "", line)
                    err_buf[k] = normalize_diagnostic_paths(line)
                }

                for (ri = 1; ri <= entry_row_count[i]; ri++) {
                    r = entry_rows[i, ri]
                    cid = m_id[r]
                    mode = m_mode[r]
                    if (mode == "check-ok") {
                        obs = classify_status(code)
                        if (obs != "normal")
                            fail_entry(cid " " obs " (exit " code ")", out_n, err_n)
                        if (code != 0)
                            fail_entry(cid " rejected-valid (exit " code ")", out_n, err_n)
                        if (err_n != 0)
                            fail_entry(cid " expected empty check stderr", out_n, err_n)
                        if (out_n != 1 || out_buf[1] != "Type checking passed!")
                            fail_entry(cid " malformed-output: missing check success record", out_n, err_n)
                    } else if (mode == "check-fail") {
                        obs = classify_rejection(code, out_n, err_n, m_diag[r], m_needle[r])
                        printf "%s\t%s\t%d\t%s\n", m_order[r], cid, code, obs >> rej_file
                        if (obs != "rejected-invalid")
                            fail_entry(cid " " obs " (exit " code "; expected located diagnostic: " m_needle[r] ")", out_n, err_n)
                        check_decoded(cid, err_n, out_n)
                    } else if (mode == "check-ok-windows") {
                        if (code != 0)
                            fail_entry(cid " expected Windows-target check success (" route " stdlib), got " code, out_n, err_n)
                        if (err_n != 0)
                            fail_entry(cid " expected empty Windows-target check stderr (" route " stdlib)", out_n, err_n)
                    } else if (mode == "check-fail-windows") {
                        if (code == 0)
                            fail_entry(cid " expected Windows-target check failure (" route " stdlib)", out_n, err_n)
                        found_needle = 0
                        for (k = 1; k <= err_n; k++) {
                            if (index(err_buf[k], m_needle[r]) > 0) {
                                found_needle = 1
                                break
                            }
                        }
                        if (!found_needle)
                            fail_entry(cid " Windows-target stderr did not match expectation (" route " stdlib): " m_needle[r], out_n, err_n)
                        check_decoded(cid " (" route " stdlib)", err_n, out_n)
                    } else {
                        fail_entry(cid " unexpected mode in check batch: " mode, out_n, err_n)
                    }
                    if (parity_file != "") {
                        printf "%s|exit|%d\n", cid, code >> parity_file
                        delete diagnostic_ids
                        diagnostic_id_count = 0
                        primary = 1
                        for (k = 1; k <= err_n; k++) {
                            line = err_buf[k]
                            # The excerpt and unlabelled caret are presentation.
                            # Keep every location and every text-bearing line.
                            if (line ~ /^ *[0-9]+ *\|/ || line ~ /^ *\|[ ^~]*$/) continue
                            if (line ~ /^(error|warning|note)(\[[A-Z][0-9]+\])?: /) primary = 1
                            kind = "stderr"
                            if (line ~ /^  --> / && primary) {
                                kind = "primary"
                                primary = 0
                            }
                            printf "%s|%s|%s\n", cid, kind, normalize_diagnostic_ids(line) >> parity_file
                        }
                    }
                }
            }

            if ((getline end_line) <= 0)
                fail_entry(label " missing CHECK_BATCH_END sentinel", 0, 0)
            sub(/\r$/, "", end_line)
            if (end_line != "CHECK_BATCH_END|" n_entries)
                fail_entry(label " unexpected CHECK_BATCH_END sentinel: " end_line " (expected " n_entries ")", 0, 0)
            if ((getline trailing) > 0)
                fail_entry(label " unexpected trailing line after CHECK_BATCH_END: " trailing, 0, 0)
            close(rej_file)
            if (parity_file != "") close(parity_file)
            if (checked_file != "") {
                printf "%d\n", total > checked_file
                close(checked_file)
            }
            exit 0
        }
    ' < "$_ccb_out"
}

require_check_parity() {
    awk -v label="$1" -v host_file="$2" '
        function mismatch(host, embedded) {
            print "FAIL: " label " host-embedded differs from interpreted host" > "/dev/stderr"
            print "  host:          " host > "/dev/stderr"
            print "  host-embedded: " embedded > "/dev/stderr"
            failed = 1
            exit 1
        }
        function improved_primary(host, embedded) {
            if (host !~ /^[^|]+\|primary\|  --> .+:1:1$/ ||
                embedded !~ /^[^|]+\|primary\|  --> .+:[1-9][0-9]*:[1-9][0-9]*$/ ||
                embedded ~ /:1:1$/) return 0
            sub(/:[0-9]+:[0-9]+$/, "", host)
            sub(/:[0-9]+:[0-9]+$/, "", embedded)
            return host == embedded
        }
        function embedded_stdlib_source_label(host, embedded,    tag, pos, prefix, rest, mod) {
            tag = "the compiler\047s own stdlib."
            pos = index(embedded, tag)
            if (pos == 0) return 0
            prefix = substr(embedded, 1, pos - 1)
            rest = substr(embedded, pos + length(tag))
            mod = rest
            sub(/[^A-Za-z0-9_.].*$/, "", mod)
            rest = substr(rest, length(mod) + 1)
            gsub(/\./, "/", mod)
            return host == (prefix "stdlib/" mod ".tl" rest)
        }
        {
            if ((getline host < host_file) != 1) mismatch("<missing record>", $0)
            if (host != $0 && !improved_primary(host, $0) && !embedded_stdlib_source_label(host, $0)) mismatch(host, $0)
        }
        END {
            if (failed) exit 1
            if ((getline host < host_file) != 0) mismatch(host, "<missing record>")
        }
    ' < "$3"
}

run_case() {
    out=$1
    err=$2
    shift 2
    # Run the case once. A crash is a real bug, not a flake — do not retry it.
    set +e
    "$@" < /dev/null > "$out" 2> "$err"
    code=$?
    set -e
}

show_stream_if_nonempty() {
    label=$1
    file=$2
    if [ -s "$file" ]; then
        echo "$label:" >&2
        sed 's/^/  /' "$file" >&2 || true
    fi
}

count_and_validate_manifest() {
    awk -F '|' '
        !/^#/ && NF {
            if (NF != 5 || $1 == "" || seen[$1]++) invalid = 1
            count++
        }
        END { if (invalid) exit 1; print count + 0 }
    ' "$1"
}

# Plan all manifest cases into parallel pool jobs:
#   - heavy check-host-NN chunks first (LPT-sorted) so slow network/sync/compiler
#     batches never tail-straggle
#   - check-win-src-01 / check-win-emb-01: Windows-target source & embedded routes
#   - run-compile-NN -> run-exec-NN: compile --batch + assemble/link/exec chunks
#   - remaining light check-host-NN chunks last to pack the tail tightly
plan_safety_pool() {
    JOBS_DIR="$WORKDIR/jobs"
    RUN_DIR="$WORKDIR/run"
    mkdir -p "$JOBS_DIR" "$RUN_DIR" "$WORKDIR_ABS/run-embedded" \
        "$WORKDIR_ABS/embedded-stdlib-cwd" "$WORKDIR_ABS/source-stdlib-cwd/stdlib"
    POOL_QUEUE="$JOBS_DIR/pool.queue"
    : > "$POOL_QUEUE"

    # Resolve any @loc{...} diagnostic anchors up front (only matching rows
    # invoke resolve_source_locations, avoiding a per-row shell loop).
    ANCHORS_FILE="$WORKDIR/manifest.anchors"
    : > "$ANCHORS_FILE"
    if grep -q '@loc{' "$NORMALIZED_MANIFEST"; then
        grep '@loc{' "$NORMALIZED_MANIFEST" |
            while IFS='|' read -r _cid _mode _src _exp _needle || [ -n "$_cid" ]; do
                case "$_cid" in
                    "" | \#*) continue ;;
                esac
                case "$_mode:$_exp" in
                    check-fail:*'@loc{'*)
                        _resolved=$(resolve_source_locations "$_exp") ||
                            fail "$_cid invalid diagnostic location"
                        printf '%s|%s\n' "$_cid" "$_resolved"
                        ;;
                esac
            done > "$ANCHORS_FILE"
    fi

    ROOT_HOST=$(host_path "$ROOT")
    WORKDIR_HOST=$(host_path "$WORKDIR_ABS")
    RUN_DIR_HOST=$(host_path "$WORKDIR_ABS/run")
    EMBEDDED_RUN_DIR_HOST=$(host_path "$WORKDIR_ABS/run-embedded")
    JOBS_DIR_HOST=$(host_path "$WORKDIR_ABS/jobs")

    awk -F '|' \
        -v anchors_file="$ANCHORS_FILE" \
        -v jobs_dir="$JOBS_DIR" \
        -v root_host="$ROOT_HOST" \
        -v run_dir_host="$RUN_DIR_HOST" \
        -v embedded_run_dir_host="$EMBEDDED_RUN_DIR_HOST" \
        -v build_target="$BUILD_TARGET" \
        -v check_chunk_size="$SAFETY_CHECK_CHUNK_SIZE" \
        -v run_chunk_size="$SAFETY_RUN_CHUNK_SIZE" \
        -v cap="$SAFETY_JOB_CAP_MIB" \
        -v queue="$POOL_QUEUE" '
        function fail_plan(msg) {
            print "FAIL: " msg > "/dev/stderr"
            failed = 1
            exit 1
        }
        function safe_name(s,    out) {
            out = s
            gsub(/[/\\:]/, "_", out)
            return out
        }
        function emit_job(name, needs) {
            if (needs == "") needs = "-"
            print name "|" cap "|" needs >> queue
        }
        function verify_and_weight_source(cid, src, want_weight,    rc, fline, w) {
            if (src in src_checked) {
                if (want_weight && !(src in src_weight)) {
                    # Already checked for non-host mode; weigh now.
                } else {
                    return
                }
            }
            w = 0
            rc = (getline fline < src)
            if (rc < 0) fail_plan(cid " source does not exist: " src)
            src_checked[src] = 1
            if (want_weight) {
                while (rc > 0) {
                    w += length(fline) + 1
                    if (fline ~ /\(import[[:space:]]+compiler_/) {
                        w += 50000
                    } else if (fline ~ /\(import[[:space:]]+stdlib\.net\./) {
                        w += 30000
                    } else if (fline ~ /\(import[[:space:]]+stdlib\.(sync|fs|process|http|tls|crypto)/) {
                        w += 10000
                    } else if (fline ~ /\(import[[:space:]]+\((sync|thread)\./) {
                        w += 8000
                    } else if (fline ~ /\(import[[:space:]]+stdlib\./) {
                        w += 1000
                    } else if (fline ~ /\(import[[:space:]]/) {
                        w += 500
                    }
                    rc = (getline fline < src)
                }
                src_weight[src] = w
            }
            close(src)
        }
        BEGIN {
            while ((getline aline < anchors_file) > 0) {
                sub(/\r$/, "", aline)
                sep = index(aline, "|")
                if (sep > 1) anchors[substr(aline, 1, sep - 1)] = substr(aline, sep + 1)
            }
            close(anchors_file)
            row_order = 0
        }
        {
            sub(/\r$/, "")
            cid = $1
            if (cid == "" || cid ~ /^#/) next
            mode = $2
            src = $3
            exp_code = $4
            needle = $5
            if (mode == "") fail_plan(cid " missing mode")
            if (src == "") fail_plan(cid " missing source")
            if (mode == "check-ok" || mode == "check-ok-windows") {
                diag = src
            } else if (mode == "check-fail") {
                if (needle == "" || needle == "-") fail_plan(cid " check-fail missing stderr expectation")
                diag = src
                if (exp_code != "-") {
                    if (index(exp_code, "@loc{") > 0) {
                        if (!(cid in anchors)) fail_plan(cid " invalid diagnostic location")
                        diag = anchors[cid]
                    } else {
                        diag = exp_code
                    }
                }
            } else if (mode == "check-fail-windows") {
                if (needle == "" || needle == "-") fail_plan(cid " check-fail-windows missing stderr expectation")
                diag = src
            } else if (mode == "run-exit") {
                diag = exp_code
            } else if (mode == "run-trap") {
                if (needle == "" || needle == "-") fail_plan(cid " run-trap missing stderr expectation")
                diag = exp_code
            } else {
                fail_plan(cid " has unknown safety corpus mode: " mode)
            }
            row_order++
            resolved = row_order "|" cid "|" mode "|" src "|" diag "|" needle
            if (mode == "check-ok" || mode == "check-fail") {
                verify_and_weight_source(cid, src, 1)
                host_n++
                host_rows[host_n] = resolved
                host_srcs[host_n] = src
            } else if (mode == "check-ok-windows" || mode == "check-fail-windows") {
                verify_and_weight_source(cid, src, 0)
                win_n++
                win_rows[win_n] = resolved
                win_srcs[win_n] = src
            } else {
                verify_and_weight_source(cid, src, 0)
                run_n++
                run_ids[run_n] = cid
                run_modes[run_n] = mode
                run_srcs[run_n] = src
                run_codes[run_n] = diag
                run_needles[run_n] = needle
            }
        }
        END {
            if (failed) exit 1

            # Group host check-ok / check-fail rows by source so duplicate-source
            # rows share one chunk and one batch entry, then LPT-sort by weight.
            host_uniq_n = 0
            host_chunks = 0
            for (i = 1; i <= host_n; i++) {
                src_file = host_srcs[i]
                if (!(src_file in host_src_chunk)) {
                    c = int(host_uniq_n / check_chunk_size) + 1
                    host_uniq_n++
                    if (c > host_chunks) host_chunks = c
                    host_src_chunk[src_file] = c
                    host_chunk_srcs[c, ++host_chunk_src_n[c]] = src_file
                }
                c = host_src_chunk[src_file]
                host_chunk_rows[c, ++host_chunk_row_n[c]] = host_rows[i]
            }
            for (c = 1; c <= host_chunks; c++) {
                job = sprintf("check-host-%02d", c)
                w = 0
                for (ri = 1; ri <= host_chunk_row_n[c]; ri++) {
                    print host_chunk_rows[c, ri] > (jobs_dir "/" job ".meta")
                }
                for (si = 1; si <= host_chunk_src_n[c]; si++) {
                    src_file = host_chunk_srcs[c, si]
                    print root_host "/" src_file > (jobs_dir "/" job ".list")
                    w += src_weight[src_file]
                }
                close(jobs_dir "/" job ".meta")
                close(jobs_dir "/" job ".list")
                host_job[c] = job
                host_weight[c] = w
                host_emitted[c] = 0
            }
            for (rank = 1; rank <= host_chunks; rank++) {
                best = 0
                for (c = 1; c <= host_chunks; c++) {
                    if (host_emitted[c]) continue
                    if (best == 0 || host_weight[c] > host_weight[best]) best = c
                }
                host_emitted[best] = 1
                sorted_host_job[rank] = host_job[best]
            }

            # 1. Heaviest half of host check chunks first.
            heavy_end = int((host_chunks + 1) / 2)
            for (rank = 1; rank <= heavy_end; rank++) {
                emit_job(sorted_host_job[rank], "-")
            }

            # 2. Windows-target source and embedded stdlib check batches.
            if (win_n > 0) {
                sjob = "check-win-src-01"
                ejob = "check-win-emb-01"
                for (i = 1; i <= win_n; i++) {
                    print win_rows[i] > (jobs_dir "/" sjob ".meta")
                    print win_rows[i] > (jobs_dir "/" ejob ".meta")
                    if (!(win_srcs[i] in win_seen)) {
                        win_seen[win_srcs[i]] = 1
                        print win_srcs[i] > (jobs_dir "/" sjob ".list")
                        print root_host "/" win_srcs[i] > (jobs_dir "/" ejob ".list")
                    }
                }
                close(jobs_dir "/" sjob ".meta")
                close(jobs_dir "/" sjob ".list")
                close(jobs_dir "/" ejob ".meta")
                close(jobs_dir "/" ejob ".list")
                emit_job(sjob, "-")
                emit_job(ejob, "-")
            }

            # 3. Run compile --batch + assemble/link/exec chunks in the middle
            # so slow runtime chunks finish well ahead of the tail.
            run_chunks = int((run_n + run_chunk_size - 1) / run_chunk_size)
            for (c = 1; c <= run_chunks; c++) {
                cjob = sprintf("run-compile-%02d", c)
                ejob = sprintf("run-exec-%02d", c)
                start = (c - 1) * run_chunk_size + 1
                end = c * run_chunk_size
                if (end > run_n) end = run_n
                for (i = start; i <= end; i++) {
                    sname = safe_name(run_ids[i])
                    src = root_host "/" run_srcs[i]
                    stem = run_dir_host "/" sname
                    embedded_stem = embedded_run_dir_host "/" sname
                    if (build_target == "windows-x86_64") {
                        print src "|" stem ".obj|" stem ".s" > (jobs_dir "/" cjob ".list")
                        print src "|" embedded_stem ".obj|" embedded_stem ".s" > (jobs_dir "/" cjob ".embedded.list")
                    } else {
                        print src "|" stem ".s" > (jobs_dir "/" cjob ".list")
                        print src "|" embedded_stem ".s" > (jobs_dir "/" cjob ".embedded.list")
                    }
                    print run_ids[i] "|" run_modes[i] "|" stem "|" run_codes[i] "|" run_needles[i] > (jobs_dir "/" ejob ".meta")
                }
                close(jobs_dir "/" cjob ".list")
                close(jobs_dir "/" cjob ".embedded.list")
                close(jobs_dir "/" ejob ".meta")
                emit_job(cjob, "-")
                emit_job(ejob, cjob)
            }

            # 4. Lightest host check chunks last to pack the tail tightly.
            for (rank = heavy_end + 1; rank <= host_chunks; rank++) {
                emit_job(sorted_host_job[rank], "-")
            }

            printf "%d|%d|%d\n", host_n, win_n, run_n > (jobs_dir "/plan.counts")
            close(jobs_dir "/plan.counts")
        }
    ' "$NORMALIZED_MANIFEST"
}

prepare_interpreted_stdlib() (
    # Byte-equivalent source modules can use the embedded catalog (#8765).
    # The trailing non-prose comment keeps this scratch copy on the interpreter.
    dst="$WORKDIR_ABS/source-stdlib-cwd/stdlib"
    cd "$ROOT/stdlib"
    find . -type d | (cd "$dst" && xargs sh -e -c '[ "$#" -eq 0 ] || mkdir -p -- "$@"' sh)
    awk -v d="$dst" '
        {
            sub(/\r$/, "")
            if ($0 == "") next
            src = $0
            out = d "/" src
            while ((rc = (getline line < src)) > 0) print line > out
            if (rc < 0) {
                print "FAIL: cannot read stdlib source: " src > "/dev/stderr"
                exit 1
            }
            print ";; safety corpus interpreter control" > out
            close(src)
            close(out)
        }
    ' "$WORKDIR_ABS/stdlib-sources"
)

prepare_integration_root() (
    # --stdlib-root resolves both fixture imports and stdlib suffixes.
    # Keep names such as process_runtime.tl from shadowing the embedded copy.
    mkdir -p "$WORKDIR_ABS/fixtures/tests"
    cp -R "$ROOT/tests/integration" "$WORKDIR_ABS/fixtures/tests"
    cd "$WORKDIR_ABS/fixtures/tests/integration"
    awk '
        {
            sub(/\r$/, "")
            if ($0 == "") next
            if ((getline _ < $0) >= 0) {
                close($0)
                print
            }
        }
    ' "$WORKDIR_ABS/stdlib-sources" |
        xargs sh -e -c '[ "$#" -eq 0 ] || rm -f -- "$@"' sh
)

prepare_source_only_stdlib() (
    # Some corpus fixtures import modules the standalone payload omits. Give
    # the native route only those disk sources, without shadowing the payload.
    mkdir -p "$WORKDIR_ABS/source-only-stdlib"
    sed -n 's,.*"\.\./stdlib/\([^"]*\.tl\)".*,\1,p' \
        "$ROOT/src/compiler_embedded_stdlib_payload.tl" |
        LC_ALL=C sort > "$WORKDIR_ABS/embedded-sources"
    grep -Fxq core_macros.tl "$WORKDIR_ABS/embedded-sources" ||
        fail "cannot identify the embedded stdlib source inventory"
    cd "$ROOT/stdlib"
    find . -name '*.tl' -type f | sed 's,^\./,,' |
        LC_ALL=C sort > "$WORKDIR_ABS/stdlib-sources"
    LC_ALL=C comm -23 "$WORKDIR_ABS/stdlib-sources" "$WORKDIR_ABS/embedded-sources" > "$WORKDIR_ABS/source-only-sources"
    awk '
        {
            sub(/\r$/, "")
            if ($0 == "") next
            d = ($0 ~ /\//) ? $0 : "."
            if (d != ".") sub(/\/[^\/]+$/, "", d)
            if (!seen[d]++) print d
        }
    ' "$WORKDIR_ABS/source-only-sources" > "$WORKDIR_ABS/source-only-dirs"
    awk '$0 != "."' "$WORKDIR_ABS/source-only-dirs" |
        (cd "$WORKDIR_ABS/source-only-stdlib" && xargs sh -e -c '[ "$#" -eq 0 ] || mkdir -p -- "$@"' sh)
    while IFS= read -r dir; do
        target="$WORKDIR_ABS/source-only-stdlib"
        [ "$dir" = . ] || target="$target/$dir"
        awk -v want="$dir" '
            {
                sub(/\r$/, "")
                d = ($0 ~ /\//) ? $0 : "."
                if (d != ".") sub(/\/[^\/]+$/, "", d)
                if (d == want) print
            }
        ' "$WORKDIR_ABS/source-only-sources" |
            xargs -n 64 sh -e -c 't=$1; shift; [ "$#" -eq 0 ] || cp -- "$@" "$t/"' sh "$target"
    done < "$WORKDIR_ABS/source-only-dirs"
)

run_host_batch() (
    route=$1
    command=$2
    list=$3
    shift 3
    unset TYPELISP_STDLIB_ROOT
    if [ "$route" = host ]; then
        cd "$WORKDIR_ABS/source-stdlib-cwd" || exit 1
        set -- --stdlib-root "$WORKDIR_ABS/source-stdlib-cwd/stdlib" "$@"
    else
        cd "$WORKDIR_ABS/embedded-stdlib-cwd" || exit 1
        set -- --stdlib-root "$WORKDIR_ABS/source-only-stdlib" "$@"
    fi
    exec "$COMPILER" "$command" --batch "$list" --no-prebuilt-stdlib \
        --stdlib-root "$ROOT/src" --stdlib-root "$WORKDIR_ABS/fixtures/tests/integration" "$@"
)

run_check_batch_job() {
    _job=$1
    _route=$2
    _meta="$JOBS_DIR/$_job.meta"
    _stem="$JOBS_DIR/$_job"
    if [ "$_route" = host-embedded ]; then
        _stem="$_stem.embedded"
    fi
    _out="$_stem.stdout"
    _err="$_stem.stderr"
    if [ "$_route" = host-embedded ]; then
        _rej="$_stem.rejections"
        _checked=
    else
        _rej="$JOBS_DIR/$_job.rejections.tsv"
        _checked="$JOBS_DIR/$_job.checked"
    fi
    _parity=
    _list_host="$JOBS_DIR_HOST/$_job.list"
    _rc=0
    set +e
    case "$_route" in
        host | host-embedded)
            _parity="$_stem.parity"
            run_host_batch "$_route" check "$_list_host" < /dev/null > "$_out" 2> "$_err"
            _rc=$?
            ;;
        source)
            "$COMPILER" check --batch "$_list_host" \
                --target windows-x86_64 \
                --stdlib-root "$ROOT/stdlib" \
                --stdlib-root "$ROOT/src" \
                --stdlib-root "$ROOT/tests/integration" \
                < /dev/null > "$_out" 2> "$_err"
            _rc=$?
            ;;
        embedded)
            (
                cd "$WORKDIR_ABS/embedded-stdlib-cwd" &&
                exec "$COMPILER" check --batch "$_list_host" \
                    --target windows-x86_64
            ) < /dev/null > "$_out" 2> "$_err"
            _rc=$?
            ;;
        *)
            echo "FAIL: unknown check batch route: $_route" >&2
            return 1
            ;;
    esac
    set -e
    classify_check_batch_stream "$_meta" "$_out" "$_err" "$_rc" "$_route" "$_rej" "$_job ($_route)" "$_parity" "$_checked" || return 1
    if [ "$_route" = host-embedded ]; then
        require_check_parity "$_job" "$JOBS_DIR/$_job.parity" "$_parity" || return 1
    fi
}

run_compile_batch_job() {
    _job=$1
    _route=$2
    _name=$_job
    if [ "$_route" = host-embedded ]; then
        _name="$_job.embedded"
    fi
    _out="$JOBS_DIR/$_name.stdout"
    _err="$JOBS_DIR/$_name.stderr"
    _list_host="$JOBS_DIR_HOST/$_name.list"
    if [ "$BUILD_TARGET" = windows-x86_64 ]; then
        set -- --windows-coff-plan "$JOBS_DIR_HOST/$_name.plan"
    else
        set --
    fi
    set +e
    # shellcheck disable=SC2086
    run_host_batch "$_route" compile "$_list_host" \
        "$@" \
        --target "$BUILD_TARGET" \
        $TARGET_CFG_ARGS \
        --stdlib-root "$ROOT/tests/safety" \
        < /dev/null > "$_out" 2> "$_err"
    _rc=$?
    set -e
    if [ "$_rc" -ne 0 ]; then
        show_stream_if_nonempty stdout "$_out"
        show_stream_if_nonempty stderr "$_err"
        echo "FAIL: $_job ($_route) compile --batch failed with exit $_rc" >&2
        return 1
    fi
    if [ "$BUILD_TARGET" = windows-x86_64 ]; then
        # Publish one validated artifact row per runtime row for the dependent job.
        awk -f "$ROOT/scripts/validate-windows-coff-plan.awk" \
            "$JOBS_DIR/$_name.list" "$JOBS_DIR/$_name.plan" > "$JOBS_DIR/$_name.artifacts" ||
            fail "$_job ($_route) produced an invalid Windows COFF batch plan"
    fi
}

verify_run_compile_parity() {
    _compile_job=$1
    _compile_stem="$JOBS_DIR/$_compile_job"
    awk -v label="$_compile_job" \
        -v repo_root="$ROOT_HOST" \
        -v work_root="$WORKDIR_HOST" \
        -v host_file="$_compile_stem.stderr" \
        -v emb_file="$_compile_stem.embedded.stderr" "$DIAGNOSTIC_PATH_AWK"'
        BEGIN {
            line_no = 0
            while (1) {
                hr = (getline h < host_file)
                er = (getline e < emb_file)
                if (hr < 0 || er < 0) {
                    print "FAIL: " label " could not read compile diagnostics" > "/dev/stderr"
                    exit 1
                }
                if (hr == 0 && er == 0) break
                line_no++
                if (hr == 1) { sub(/\r$/, "", h); h = normalize_diagnostic_paths(h) } else h = "<eof>"
                if (er == 1) { sub(/\r$/, "", e); e = normalize_diagnostic_paths(e) } else e = "<eof>"
                if (hr != er || h != e) {
                    print "FAIL: " label " host-embedded compile diagnostics differ from interpreted host at line " line_no > "/dev/stderr"
                    print "  host:          " h > "/dev/stderr"
                    print "  host-embedded: " e > "/dev/stderr"
                    exit 1
                }
            }
            close(host_file)
            close(emb_file)
        }
    ' || return 1
    if [ "$BUILD_TARGET" = windows-x86_64 ]; then
        _source_outputs="$_compile_stem.artifacts"
        _embedded_outputs="$_compile_stem.embedded.artifacts"
    else
        _source_outputs="$_compile_stem.list"
        _embedded_outputs="$_compile_stem.embedded.list"
    fi
    while IFS='|' read -r _src _first _rest; do
        IFS='|' read -r _embedded_src _embedded_first _embedded_rest <&3 ||
            fail "$_compile_job missing host-embedded compile output for $_src"
        if [ "$BUILD_TARGET" = windows-x86_64 ]; then
            [ "$_first" = "$_embedded_first" ] ||
                fail "$_src host-embedded selected $_embedded_first, expected $_first"
            _first=${_rest%%|*}
            _embedded_first=${_embedded_rest%%|*}
        fi
        [ "$_src" = "$_embedded_src" ] && [ -s "$_first" ] && [ -s "$_embedded_first" ] ||
            fail "$_src missing a compile output ($_first, $_embedded_first)"
    done < "$_source_outputs" 3< "$_embedded_outputs"
}

run_exec_chunk_job() {
    _job=$1
    ci_timing_run "$_job" runtime env MSYS2_ARG_CONV_EXCL='*' "$CI_GATE_RUNNER" safety \
        "$JOBS_DIR_HOST/$_job.meta" "$JOBS_DIR_HOST/$_job.checked" \
        "$JOBS_DIR_HOST/run-compile-${_job#run-exec-}.artifacts" \
        "$RUNNER_AS" "$RUNNER_LD" "$RUNNER_ARCHIVE" 268435456 "$RUNNER_MANIFEST"
}

bounded_pool_run_job() {
    _bp_job=$1
    case "$_bp_job" in
        check-host-*)
            run_check_batch_job "$_bp_job" host &&
                run_check_batch_job "$_bp_job" host-embedded
            ;;
        check-win-src-*)
            run_check_batch_job "$_bp_job" source
            ;;
        check-win-emb-*)
            run_check_batch_job "$_bp_job" embedded
            ;;
        run-compile-*)
            run_compile_batch_job "$_bp_job" host &&
                run_compile_batch_job "$_bp_job" host-embedded &&
                verify_run_compile_parity "$_bp_job"
            ;;
        run-exec-*)
            run_exec_chunk_job "$_bp_job"
            ;;
        *)
            echo "FAIL: unknown safety pool job: $_bp_job" >&2
            return 1
            ;;
    esac
}

prepare_tools
if [ "$HOST_OS" = linux ]; then
    # The safety runtime is bounded by its gate and uses an untimed child wait.
    sh scripts/verify-ci-gate-runner-entry.sh "$CI_GATE_RUNNER" "$WORKDIR_ABS/entry-probe" safety ""
fi
# wide_struct_literal_reject imports the generated wide-struct declarations.
awk -f tests/integration/wide_struct_literal_decls.awk > "$WORKDIR/wide_struct_literal_decls.tl"
mv "$WORKDIR/wide_struct_literal_decls.tl" tests/integration/wide_struct_literal_decls.tl
expected_cases=$(count_and_validate_manifest "$NORMALIZED_MANIFEST") || fail "infrastructure-resource-failure: malformed or duplicate manifest row"
[ "$expected_cases" -gt 0 ] || fail "infrastructure-resource-failure: manifest contains no cases"

# A local scripts/ci-affected.sh --run whose change is only tests/safety/*.tl
# fixtures runs the cases whose source is, or names, a changed fixture
# (scripts/lib-ci-local.sh). Any other change keeps the whole manifest.
. "$ROOT/scripts/lib-ci-local.sh"
if ci_local_scope_active &&
    ! grep -v -E '^tests/safety/[^/]+[.]tl$' "$TYPELISP_CI_LOCAL_SCOPE_PATHS" > /dev/null; then
    awk -F '|' '!/^#/ && NF { print $3 }' "$NORMALIZED_MANIFEST" | LC_ALL=C sort -u > "$WORKDIR/scope.sources"
    ci_local_scope_filter "$WORKDIR/scope.sources" "$WORKDIR/scope.selected"
    awk -F '|' 'NR == FNR { keep[$0] = 1; next } /^#/ || !NF || ($3 in keep)' \
        "$WORKDIR/scope.selected" "$NORMALIZED_MANIFEST" > "$WORKDIR/manifest.scoped"
    mv "$WORKDIR/manifest.scoped" "$NORMALIZED_MANIFEST"
    scoped_cases=$(count_and_validate_manifest "$NORMALIZED_MANIFEST") ||
        fail "infrastructure-resource-failure: malformed scoped manifest"
    echo "[safety-corpus] local changed-file scope: $scoped_cases of $expected_cases case(s); hosted CI runs the whole manifest"
    expected_cases=$scoped_cases
    if [ "$expected_cases" -eq 0 ]; then
        echo "safety corpus verification passed: the local change touches no safety case"
        exit 0
    fi
fi

plan_safety_pool
prepare_source_only_stdlib
prepare_interpreted_stdlib
prepare_integration_root
POOL_DIR="$WORKDIR/pool"
bounded_pool_init "$POOL_DIR" "$SAFETY_POOL_BUDGET_MIB" "$POOL_QUEUE" ||
    fail "infrastructure-resource-failure: failed to initialize safety worker pool"
job_count=$(wc -l < "$POOL_QUEUE" | tr -d ' ')
echo "[safety-corpus] pool: $job_count job(s), $SAFETY_WORKERS worker(s), $expected_cases case(s)"
bounded_pool_start "$POOL_DIR" "$SAFETY_WORKERS" ||
    fail "infrastructure-resource-failure: failed to start safety worker pool"
bounded_pool_join "$POOL_DIR" ||
    fail "safety corpus worker pool failed"

# Merge deterministic manifest-ordered rejections.tsv from all check chunks.
: > "$WORKDIR/rejections.tsv"
if ls "$JOBS_DIR"/*.rejections.tsv >/dev/null 2>&1; then
    cat "$JOBS_DIR"/*.rejections.tsv | LC_ALL=C sort -n -k1,1 | cut -f2- > "$WORKDIR/rejections.tsv"
fi

# Verify exact accounting across host checks, Windows-target source+embedded routes, and runs.
checked=0
win_src_checked=0
win_emb_checked=0
while IFS='|' read -r _qjob _qcap _qneeds; do
    case "$_qjob" in
        run-compile-*) continue ;;
    esac
    IFS= read -r _n < "$JOBS_DIR/$_qjob.checked" ||
        fail "infrastructure-resource-failure: missing count for $_qjob"
    case "$_n" in
        '' | *[!0-9]*) fail "infrastructure-resource-failure: invalid count for $_qjob" ;;
    esac
    case "$_qjob" in
        check-host-* | run-exec-*)
            checked=$((checked + _n))
            ;;
        check-win-src-*)
            win_src_checked=$((win_src_checked + _n))
            checked=$((checked + _n))
            ;;
        check-win-emb-*)
            win_emb_checked=$((win_emb_checked + _n))
            ;;
    esac
done < "$POOL_QUEUE"

[ "$win_src_checked" -eq "$win_emb_checked" ] ||
    fail "infrastructure-resource-failure: Windows source/embedded route count mismatch ($win_src_checked vs $win_emb_checked)"
[ "$checked" -eq "$expected_cases" ] ||
    fail "infrastructure-resource-failure: executed $checked of $expected_cases cases"

if [ "$BUILD_TARGET" = windows-x86_64 ] && [ -f "$JOBS_DIR/run-compile-01.artifacts" ]; then
    awk -F '|' '
        $2 == "coff-object" { direct++ }
        $2 == "assembly" { fallback++ }
        END {
            printf "[safety-corpus] Windows COFF: %d assembler launches avoided, %d assembly fallbacks\n", direct, fallback
        }
    ' "$JOBS_DIR"/run-compile-*.artifacts
fi

echo "safety corpus verification passed for $checked case(s), with interpreted and host-embedded parity"
