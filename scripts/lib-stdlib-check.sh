#!/usr/bin/env sh
# Shared POSIX helpers for loading stdlib-check-expectations.tsv and
# validating `check --batch` CHECK_BATCH_ENTRY streams strictly on stderr.

# stdlib_check_load_tsv [TSV_PATH]
# Validate the LF-only TSV header and rows, reject duplicates/malformed entries,
# and emit validated `path\tstatus\tstderr_substring` data rows to stdout.
stdlib_check_load_tsv() {
    _sc_tsv=${1:-"${ROOT:-.}/scripts/stdlib-check-expectations.tsv"}
    if [ ! -f "$_sc_tsv" ]; then
        echo "stdlib_check_load_tsv: missing table: $_sc_tsv" >&2
        return 1
    fi
    awk -v path="$_sc_tsv" '
        BEGIN { saw_header = 0; rows = 0; failed = 0 }
        {
            if (index($0, "\r") > 0) {
                print "FAIL: " path ":" NR ": CRLF line ending forbidden in LF-only TSV" > "/dev/stderr"
                failed = 1
                exit 1
            }
            if ($0 == "" || $0 ~ /^#/) next
            if (!saw_header) {
                if ($0 != "path\tstatus\tstderr_substring") {
                    print "FAIL: " path ":" NR ": expected header path\\tstatus\\tstderr_substring" > "/dev/stderr"
                    failed = 1
                    exit 1
                }
                saw_header = 1
                next
            }
            if (split($0, f, "\t") != 3) {
                print "FAIL: " path ":" NR ": expected exactly 3 tab-separated columns" > "/dev/stderr"
                failed = 1
                exit 1
            }
            fix = f[1]; status = f[2]; needle = f[3]
            if (fix !~ /^stdlib\/tests\/.*\.tl$/ || index(fix, "/../") > 0 || fix ~ /[[:space:]]/) {
                print "FAIL: " path ":" NR ": invalid fixture path: " fix > "/dev/stderr"
                failed = 1
                exit 1
            }
            if (seen[fix]++) {
                print "FAIL: " path ":" NR ": duplicate fixture path: " fix > "/dev/stderr"
                failed = 1
                exit 1
            }
            if (status == "pass") {
                if (needle != "-") {
                    print "FAIL: " path ":" NR ": pass row must use \"-\" for stderr_substring: " fix > "/dev/stderr"
                    failed = 1
                    exit 1
                }
            } else if (status == "fail") {
                if (needle == "" || needle == "-") {
                    print "FAIL: " path ":" NR ": fail row needs a non-empty stderr_substring: " fix > "/dev/stderr"
                    failed = 1
                    exit 1
                }
            } else {
                print "FAIL: " path ":" NR ": status must be pass or fail: " status > "/dev/stderr"
                failed = 1
                exit 1
            }
            rows++
            print fix "\t" status "\t" needle
        }
        END {
            if (!failed && !saw_header) {
                print "FAIL: " path ": missing header row" > "/dev/stderr"
                failed = 1
            }
            if (!failed && rows == 0) {
                print "FAIL: " path ": table contains no data rows" > "/dev/stderr"
                failed = 1
            }
            if (failed) exit 1
        }
    ' "$_sc_tsv"
}

# stdlib_check_validate_batch META_TSV BATCH_OUT [JOB_LABEL] [MODE]
# Validate a `check --batch` stdout stream against a 3-column TSV metadata file
# (`path\tstatus\tstderr_substring`). Fail needles match strictly against the
# entry's stderr buffer (err_buf), never stdout (out_buf).
# MODE is "stdlib" (logs `[stdlib] checking ...`) or "selfhost" (logs `  ok: ...`).
stdlib_check_validate_batch() {
    _sc_meta=$1
    _sc_batch=$2
    _sc_job=${3:-batch}
    _sc_mode=${4:-selfhost}
    awk -v meta_file="$_sc_meta" -v batch_file="$_sc_batch" -v job_id="$_sc_job" -v mode="$_sc_mode" '
        function show_entry_streams(out_n, err_n,    k) {
            if (out_n > 0) {
                print "stdout:" > "/dev/stderr"
                for (k = 1; k <= out_n; k++) print "  " out_buf[k] > "/dev/stderr"
            }
            if (err_n > 0) {
                print "stderr:" > "/dev/stderr"
                for (k = 1; k <= err_n; k++) print "  " err_buf[k] > "/dev/stderr"
            }
        }
        BEGIN {
            total = 0
            failed = 0
            while ((getline mline < meta_file) > 0) {
                sub(/\r$/, "", mline)
                if (split(mline, mf, "\t") != 3) {
                    print "FAIL: " job_id " malformed check batch meta row: " mline > "/dev/stderr"
                    exit 1
                }
                m_fix[total] = mf[1]
                m_want[total] = mf[2]
                m_snip[total] = mf[3]
                total++
            }
            close(meta_file)
            if (total == 0) {
                print "FAIL: " job_id " empty check batch" > "/dev/stderr"
                exit 1
            }
            for (i = 0; i < total; i++) {
                if ((getline hdr < batch_file) <= 0) {
                    print "FAIL: " job_id " truncated before entry " i " (" m_fix[i] ")" > "/dev/stderr"
                    exit 1
                }
                sub(/\r$/, "", hdr)
                if (hdr !~ /^CHECK_BATCH_ENTRY\|[0-9]+\|[0-9]+\|[0-9]+\|[0-9]+\|/) {
                    print "FAIL: " job_id " malformed batch header at entry " i ": " hdr > "/dev/stderr"
                    exit 1
                }
                split(hdr, hf, "|")
                if ((hf[2] + 0) != i) {
                    print "FAIL: " job_id " entry index mismatch: expected " i ", got " hf[2] > "/dev/stderr"
                    exit 1
                }
                code = hf[3] + 0
                out_n = hf[4] + 0
                err_n = hf[5] + 0
                delete out_buf
                delete err_buf
                err_text = ""
                for (k = 1; k <= out_n; k++) {
                    if ((getline line < batch_file) <= 0) {
                        print "FAIL: " m_fix[i] " truncated batch stdout" > "/dev/stderr"
                        exit 1
                    }
                    sub(/\r$/, "", line)
                    out_buf[k] = line
                }
                for (k = 1; k <= err_n; k++) {
                    if ((getline line < batch_file) <= 0) {
                        print "FAIL: " m_fix[i] " truncated batch stderr" > "/dev/stderr"
                        exit 1
                    }
                    sub(/\r$/, "", line)
                    err_buf[k] = line
                    err_text = (k == 1 ? line : err_text "\n" line)
                }
                fix = m_fix[i]
                want = m_want[i]
                snip = m_snip[i]
                if (mode == "stdlib") {
                    print "[stdlib] checking " fix " (--stdlib-root)"
                }
                if (want == "pass") {
                    if (code == 0) {
                        if (mode != "stdlib") print "  ok: " fix
                    } else {
                        print "FAIL: " fix " expected check success, got exit " code > "/dev/stderr"
                        show_entry_streams(out_n, err_n)
                        failed = 1
                    }
                } else if (want == "fail") {
                    if (code == 0) {
                        print "FAIL: " fix " expected check failure, got success" > "/dev/stderr"
                        show_entry_streams(out_n, err_n)
                        failed = 1
                    } else if (index(err_text, snip) > 0) {
                        if (mode != "stdlib") print "  ok (reject): " fix
                    } else {
                        print "FAIL: " fix " stderr did not contain expected diagnostic" > "/dev/stderr"
                        print "expected substring: " snip > "/dev/stderr"
                        show_entry_streams(out_n, err_n)
                        failed = 1
                    }
                } else {
                    print "FAIL: " fix " invalid expected status: " want > "/dev/stderr"
                    failed = 1
                }
            }
            if ((getline end_hdr < batch_file) <= 0) {
                print "FAIL: " job_id " missing CHECK_BATCH_END trailer" > "/dev/stderr"
                exit 1
            }
            sub(/\r$/, "", end_hdr)
            if (end_hdr != ("CHECK_BATCH_END|" total)) {
                print "FAIL: " job_id " bad CHECK_BATCH_END trailer: " end_hdr > "/dev/stderr"
                exit 1
            }
            if ((getline extra_line < batch_file) > 0) {
                print "FAIL: " job_id " unexpected trailing batch output: " extra_line > "/dev/stderr"
                exit 1
            }
            close(batch_file)
            if (failed) exit 1
        }
    '
}
