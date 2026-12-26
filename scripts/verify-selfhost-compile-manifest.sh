#!/usr/bin/env sh
set -eu

# verify-selfhost-compile-manifest.sh - selfhost assembly compile manifest.
#
# The manifest lists TypeLisp sources to compile. This runner compiles each
# entry with an already-built TypeLisp compiler, then checks the generated
# assembly for the expected main-label policy and text markers. A `none` case is
# a mainless library module: it compiles with --no-entry (#7071), in chunks of
# its own after the executable cases, and must emit no entry label.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

. "$ROOT/scripts/lib-ci-timing.sh"
. "$ROOT/scripts/lib-bounded-pool.sh"
. "$ROOT/scripts/lib-manifest.sh"
. "$ROOT/scripts/lib-build-invariance-batch.sh"
BOUNDED_POOL_LABEL=selfhost-compile

if [ "$#" -ne 0 ]; then
    echo "usage: scripts/verify-selfhost-compile-manifest.sh" >&2
    exit 2
fi

HOST_OS=linux
case "$(uname -s)" in
    Linux*) HOST_OS=linux ;;
    MINGW* | MSYS* | CYGWIN*) HOST_OS=windows ;;
    *) ;;
esac

MANIFEST=${TYPELISP_COMPILE_MANIFEST:-src/compile_manifest.d}
WORKDIR=${TYPELISP_COMPILE_MANIFEST_WORKDIR:-target/selfhost-compile-manifest}
EXPECTATION_MODE=${TYPELISP_COMPILE_MANIFEST_EXPECTATION_MODE:-stage0}
# The batch driver scopes each entry's compile in its own arena region
# (compile-cli-run-batch-entries), so a chunk's peak memory is the heaviest
# single compile, not the sum of all entries. src/main.tl is always isolated
# into its own singleton chunk so it never shares a batch process with other
# entries, and library rows are LPT-greedy bin-packed across chunks so heavy
# compiler modules (backend/lower/regalloc/cli-driver) spread evenly across
# workers instead of forming a single straggler chunk. Using 6-entry chunks on
# both hosts packs the 64 library modules into 11 bins beside the isolated
# src/main.tl singleton (12 heavy chunks total, divisible by 1, 2, 3 and 4
# workers) so no heavy chunk spills into an idle final wave.
if [ -n "${TYPELISP_COMPILE_MANIFEST_BATCH_SIZE:-}" ]; then
    BATCH_CHUNK_SIZE=$TYPELISP_COMPILE_MANIFEST_BATCH_SIZE
else
    BATCH_CHUNK_SIZE=6
fi

case "$EXPECTATION_MODE" in
    stage0 | stage1) ;;
    *)
        echo "unknown compile manifest expectation mode: $EXPECTATION_MODE" >&2
        exit 1
        ;;
esac

case "$BATCH_CHUNK_SIZE" in
    "" | *[!0-9]*)
        echo "invalid compile manifest batch size: $BATCH_CHUNK_SIZE" >&2
        exit 1
        ;;
esac
if [ "$BATCH_CHUNK_SIZE" -lt 1 ]; then
    echo "invalid compile manifest batch size: $BATCH_CHUNK_SIZE" >&2
    exit 1
fi

# Admission reserves each compiler's enforced cap (Linux cgroup or Windows
# Job Object). Four 2048 MiB reservations fit the fixed 8192 MiB budget.
MANIFEST_POOL_WORKERS=${TYPELISP_COMPILE_MANIFEST_WORKERS:-4}
case "$MANIFEST_POOL_WORKERS" in
    1 | 2 | 3 | 4) ;;
    *)
        echo "invalid TYPELISP_COMPILE_MANIFEST_WORKERS: $MANIFEST_POOL_WORKERS (expected 1-4)" >&2
        exit 2
        ;;
esac
MANIFEST_POOL_CHUNK_CAP_MIB=2048
MANIFEST_POOL_BUDGET_MIB=8192
MANIFEST_CHECK_EXPECTATIONS=0
MANIFEST_POOL_JOB_TIMEOUT_SECONDS=900
# Internal: only the pool self-test turns enforcement off, on Windows, where
# the Job Object wrapper cannot launch its shell-script compiler.
MANIFEST_POOL_ENFORCE_CAPS=1
MANIFEST_POOL_DIR=
MANIFEST_POOL_PEAK_BYTES=0
MANIFEST_POOL_PEAK_LABEL=

MANIFEST_INPUT="$WORKDIR/compile-manifest.normalized.txt"
BATCH_INPUT="$WORKDIR/compile-batch.txt"
BATCH_LIBRARY_INPUT="$WORKDIR/compile-batch-library.txt"
BATCH_CHUNK_DIR="$WORKDIR/compile-batch-chunks"
COMPILER=
if [ -n "${TYPELISP_BIN:-}" ]; then
    COMPILER=$TYPELISP_BIN
else
    # Local-development fallback: fetch the published
    # self-hosted stage0 (CI always passes a compiler via TYPELISP_BIN).
    . "$ROOT/scripts/lib-stage0.sh"
    COMPILER=$(resolve_stage0_compiler "$ROOT") || exit 1
fi

if [ ! -f "$COMPILER" ]; then
    echo "typelisp compiler does not exist: $COMPILER" >&2
    exit 1
fi

if [ ! -d "$MANIFEST" ]; then
    echo "compile manifest directory does not exist: $MANIFEST" >&2
    exit 1
fi

rm -rf "$WORKDIR"
mkdir -p "$WORKDIR"
manifest_concat_dir "$MANIFEST" > "$MANIFEST_INPUT"

GATE_FAIL_PREFIX='FAIL: '
. "$ROOT/scripts/lib-gate.sh"

run_with_heartbeat_capture() {
    heartbeat_label=$1
    heartbeat_stdout=$2
    heartbeat_stderr=$3
    shift 3

    "$@" > "$heartbeat_stdout" 2> "$heartbeat_stderr" &
    heartbeat_cmd_pid=$!
    (
        _hb_sleep_pid=
        trap '[ -z "$_hb_sleep_pid" ] || kill "$_hb_sleep_pid" 2>/dev/null || true; exit 0' TERM INT
        while kill -0 "$heartbeat_cmd_pid" 2>/dev/null; do
            sleep "${TYPELISP_COMPILE_MANIFEST_HEARTBEAT_SECONDS:-30}" &
            _hb_sleep_pid=$!
            wait "$_hb_sleep_pid" 2>/dev/null || true
            _hb_sleep_pid=
            if kill -0 "$heartbeat_cmd_pid" 2>/dev/null; then
                echo "[selfhost-compile] ${heartbeat_label} still running"
            fi
        done
    ) &
    heartbeat_pid=$!

    heartbeat_status=0
    wait "$heartbeat_cmd_pid" || heartbeat_status=$?
    kill "$heartbeat_pid" 2>/dev/null || true
    wait "$heartbeat_pid" 2>/dev/null || true
    return "$heartbeat_status"
}

# A case's contains / not-contains / count-at-least directives are checked in
# one pass once its `end` is read. Collecting them costs no process:
# each directive becomes one row of the case's expectation file and one or two
# keys. At `end`, one `grep -F -f` keeps every assembly line that holds any key
# -- a needle, the bare symbol of a symbol needle, a main-label or `# TODO`
# marker, or a stage1 symbol-metadata row -- and one awk decides every
# directive from those lines. A per-directive grep cost a process and a full
# scan of the assembly per needle, which dominated this gate on Windows.
#
# The decisions are the per-directive ones, in order:
# - contains: a line contains the needle; else a line matches the needle's
#   symbol regex; else, in stage1 mode, the compact spelling that stage1
#   symbol metadata gives the needle's readable symbol.
# - not-contains: no line contains the needle, and neither fallback matches.
# - count-at-least: the needle's line count; if that is below the minimum, the
#   symbol regex's line count when it is positive, else (stage1) the summed
#   compact line counts.
# Every symbol regex requires its bare symbol literally (an abort helper's
# operand-thunk alternative has its own `tl_abort_thunk.` key), so keeping only the
# lines that hold a key never drops a line a regex would have matched;
# `expectation_add` refuses a needle for which that does not hold. Compact
# spellings are known only after the metadata is read, so that rare fallback
# rereads the assembly inside the same awk process.

# Set expectation_symbol to the bare symbol of a symbol needle, or to empty.
# The needle forms and their order are those of the symbol regexes below.
expectation_symbol_for() {
    expectation_symbol=
    case "$1" in
        match_nested) expectation_symbol=_match_ ;;
        .L_tl_*:)
            expectation_symbol=${1#.L_tl_}
            expectation_symbol=${expectation_symbol%:}
            ;;
        .L_tl_*) expectation_symbol=${1#.L_tl_} ;;
        _tl_*:)
            expectation_symbol=${1#_tl_}
            expectation_symbol=${expectation_symbol%:}
            ;;
        _tl_*) expectation_symbol=${1#_tl_} ;;
        call\ _tl_*) expectation_symbol=${1#call _tl_} ;;
        call\ .L_tl_*) expectation_symbol=${1#call .L_tl_} ;;
    esac
}

# Record one directive of the current case: KIND NEEDLE [MINIMUM].
expectation_add() {
    [ -n "$2" ] || fail "$case_id has an empty $1 needle"
    case "$2" in
        *"$EXPECTATION_TAB"*) fail "$case_id $1 needle contains a tab: [$2]" ;;
    esac
    printf '%s\t%s\t%s\n' "$1" "$2" "${3:-}" >> "$case_expectations"
    printf '%s\n' "$2" >> "$case_expectation_keys"
    expectation_symbol_for "$2"
    case "$2" in
        match_nested | .L_tl_* | _tl_* | call\ _tl_* | call\ .L_tl_*)
            case "$expectation_symbol" in
                "" | *[!A-Za-z0-9_]*)
                    fail "$case_id $1 needle [$2] has symbol [$expectation_symbol]; symbol needles need a non-empty [A-Za-z0-9_] symbol"
                    ;;
            esac
            printf '%s\n' "$expectation_symbol" >> "$case_expectation_keys"
            case "$2" in
                "call _tl_oob_abort_at" | "call _tl_div_abort_at" | "call _tl_shift_abort_at" | "call _tl_panic_at")
                    printf '%s\n' "tl_abort_thunk." >> "$case_expectation_keys"
                    ;;
            esac
            ;;
    esac
}

expectation_case_begin() {
    case_expectations="$case_dir/expectations.tsv"
    case_expectation_keys="$case_dir/expectation-keys.txt"
    printf 'main:\n_tl_start:\n# TODO\ntypelisp-symbol\n#t\n' > "$case_expectation_keys"
    : > "$case_expectations"
}

# Check the current case: its assembly exists, has no `# TODO`, satisfies its
# main policy, and satisfies every recorded directive. The first failure is
# reported with the message the per-directive checks used.
expectation_case_check() {
    asm_path="$case_dir/$case_id.s"
    [ -f "$asm_path" ] || fail "$case_id batch compile did not produce assembly: $asm_path"
    candidates="$case_dir/expectation-lines.txt"
    grep_status=0
    grep -F -f "$case_expectation_keys" -- "$asm_path" > "$candidates" || grep_status=$?
    [ "$grep_status" -le 1 ] || fail "$case_id expectation scan failed (grep exited $grep_status)"
    verdict=$(awk \
        -v case_id="$case_id" \
        -v main_policy="$main_policy" \
        -v mode="$EXPECTATION_MODE" \
        -v asm_path="$asm_path" \
        -v directives="$case_expectations" \
        "$EXPECTATION_AWK" "$candidates") ||
        fail "$case_id expectation evaluation failed"
    [ -z "$verdict" ] || fail "$verdict"
}

EXPECTATION_TAB=$(printf '\t')
EXPECTATION_AWK='
function starts(s, p) { return substr(s, 1, length(p)) == p }
function ends(s, p) { return length(s) >= length(p) && substr(s, length(s) - length(p) + 1) == p }
function no_colon(s) { return ends(s, ":") ? substr(s, 1, length(s) - 1) : s }
function after_colon_colon(s,    at) {
    while ((at = index(s, "_u2etl_colon_colon")) > 0) s = substr(s, at + 18)
    return s
}
# The symbol regex, stage1 readable symbol and compact check form of needle i.
function derive(i,    s, sym, an, word, lead) {
    s = needle[i]
    an = "[A-Za-z0-9_]"
    word = "([^A-Za-z0-9_]|$)"
    lead = "(_tl_(" an "+_u2etl_colon_colon|" an "+_)?|tl_)"
    re[i] = ""
    thunk[i] = ""
    sym = ""
    if (s == "match_nested") { re[i] = "_match_"; sym = "_match_" }
    else if (starts(s, ".L_tl_") && ends(s, ":")) { sym = no_colon(substr(s, 7)); re[i] = "(_tl__u2eL_tl_" sym "|_tl_" sym "|\\.L_tl_" sym ")" }
    else if (starts(s, ".L_tl_")) { sym = substr(s, 7); re[i] = "(_tl__u2eL_tl_" sym "|_tl_" sym "|\\.L_tl_" sym ")" }
    else if (starts(s, "_tl_") && ends(s, ":")) { sym = no_colon(substr(s, 5)); re[i] = "^" lead sym ":$" }
    else if (starts(s, "_tl_")) { sym = substr(s, 5); re[i] = lead sym word }
    else if (starts(s, "call _tl_")) {
        sym = substr(s, 10)
        re[i] = "call[ \t\v\f\r]+" lead sym word
        # Located aborts call a local thunk for the same runtime helper, or a
        # shared operand thunk named by the first letter of the helper.
        if (sym ~ /^(oob_abort|div_abort|shift_abort|panic)_at$/) {
            thunk[i] = "tl_abort_thunk."
            re[i] = "call[ \t\v\f\r]+((" lead "|\\.L_tl_abort_tl_)" sym word "|tl_abort_thunk\\." substr(sym, 1, 1) "\\.)"
        }
    }
    else if (starts(s, "call .L_tl_")) { sym = substr(s, 12); re[i] = "call[ \t\v\f\r]+(_tl__u2eL_tl_" sym "|_tl_" sym "|\\.L_tl_" sym ")" }
    symbol[i] = sym
    readable[i] = ""
    form[i] = ""
    if (starts(s, ".L_tl_") && ends(s, ":")) { readable[i] = "_tl__u2e" substr(no_colon(s), 2); form[i] = "colon" }
    else if (starts(s, ".L_tl_")) { readable[i] = "_tl__u2e" substr(s, 2); form[i] = "word" }
    else if (starts(s, "_tl_") && ends(s, ":")) { readable[i] = "_tl_" after_colon_colon(no_colon(substr(s, 5))); form[i] = "colon" }
    else if (starts(s, "_tl_")) { readable[i] = "_tl_" after_colon_colon(substr(s, 5)); form[i] = "word" }
    else if (starts(s, "call _tl_")) { readable[i] = "_tl_" after_colon_colon(substr(s, 10)); form[i] = "call" }
    else if (starts(s, "call .L_tl_")) { readable[i] = "_tl__u2e" substr(s, 7); form[i] = "call" }
    else if (ends(s, ":")) { readable[i] = "_tl_" no_colon(s); form[i] = "colon" }
}
function compact_hit(line, j) {
    if (compact_form[j] == "colon") return index(line, compact_name[j] ":") > 0
    if (compact_form[j] == "call") return line ~ ("call[ \t\v\f\r]+" compact_name[j] "([^A-Za-z0-9_]|$)")
    return line ~ (compact_name[j] "([^A-Za-z0-9_]|$)")
}
function missing(i) { return case_id " assembly is missing expected text [" needle[i] "] in " mode " mode (assembly: " asm_path ")" }
BEGIN {
    n = 0
    while ((getline row < directives) > 0) {
        n++
        tab = index(row, "\t")
        kind[n] = substr(row, 1, tab - 1)
        rest = substr(row, tab + 1)
        tab = index(rest, "\t")
        needle[n] = substr(rest, 1, tab - 1)
        minimum[n] = substr(rest, tab + 1) + 0
        derive(n)
        lit[n] = 0
        rec[n] = 0
        if (mode == "stage1" && readable[n] != "") wanted[readable[n]] = 1
    }
    close(directives)
    todo = 0
    mains = 0
    starts_seen = 0
}
{
    line = $0
    if (index(line, "# TODO") > 0) todo = 1
    if (line == "main:") mains++
    if (line == "_tl_start:") starts_seen++
    if (mode == "stage1") {
        split(line, w, " ")
        if (w[1] == "#" && w[2] == "typelisp-symbol" && (w[4] in wanted)) compacts[w[4]] = compacts[w[4]] " " w[3]
        if (w[1] == "#t" && (w[3] in wanted)) compacts[w[3]] = compacts[w[3]] " " w[2]
    }
    for (i = 1; i <= n; i++) {
        if (index(line, needle[i]) > 0) lit[i]++
        if (re[i] != "" && (index(line, symbol[i]) > 0 || (thunk[i] != "" && index(line, thunk[i]) > 0)) && line ~ re[i]) rec[i]++
    }
}
END {
    if (todo) { print case_id " assembly still contains # TODO"; exit }
    if (main_policy == "exactly-one") {
        if (mains == 0 && mode == "stage1") {
            if (starts_seen != 1) { print case_id " expected exactly one stage1 _tl_start: entry fallback, found " starts_seen; exit }
        } else if (mains != 1) { print case_id " expected exactly one main: label, found " mains; exit }
    } else if (main_policy == "present") {
        if (mains == 0 && mode == "stage1") {
            if (starts_seen < 1) { print case_id " expected a main: label or stage1 _tl_start: entry fallback"; exit }
        } else if (mains < 1) { print case_id " expected a main: label"; exit }
    } else if (main_policy == "none") {
        if (mains != 0) { print case_id " expected no main: label, found " mains; exit }
        if (starts_seen != 0) { print case_id " expected no _tl_start: entry, found " starts_seen; exit }
    } else if (main_policy != "skip") { print case_id " has unknown main policy: " main_policy; exit }
    # The stage1 compact fallback, for directives the other routes left open.
    pairs = 0
    for (i = 1; i <= n; i++) {
        cnt[i] = 0
        open_i = (kind[i] == "contains" && lit[i] == 0 && rec[i] == 0) ||
            (kind[i] == "not-contains" && lit[i] == 0 && rec[i] == 0) ||
            (kind[i] == "count-at-least" && lit[i] < minimum[i] && rec[i] == 0)
        if (!open_i || mode != "stage1" || readable[i] == "" || !(readable[i] in compacts)) continue
        m = split(compacts[readable[i]], names, " ")
        for (k = 1; k <= m; k++) {
            pairs++
            compact_owner[pairs] = i
            compact_name[pairs] = names[k]
            compact_form[pairs] = form[i]
        }
    }
    if (pairs > 0) {
        while ((getline full < asm_path) > 0)
            for (j = 1; j <= pairs; j++)
                if (compact_hit(full, j)) cnt[compact_owner[j]]++
        close(asm_path)
    }
    for (i = 1; i <= n; i++) {
        if (kind[i] == "contains") {
            if (lit[i] == 0 && rec[i] == 0 && cnt[i] == 0) { print missing(i); exit }
        } else if (kind[i] == "not-contains") {
            if (lit[i] > 0) { print case_id " assembly contains forbidden text [" needle[i] "] in " mode " mode (assembly: " asm_path ")"; exit }
            if (rec[i] > 0 || cnt[i] > 0) { print case_id " assembly contains forbidden qualified text for [" needle[i] "] in " mode " mode (assembly: " asm_path ")"; exit }
        } else {
            count = lit[i]
            if (count < minimum[i]) count = rec[i] > 0 ? rec[i] : cnt[i]
            if (count < minimum[i]) { print case_id " assembly has " count " occurrence(s) of [" needle[i] "] in " mode " mode, expected at least " minimum[i] " (assembly: " asm_path ")"; exit }
        }
    }
}
'

prepare_compile_batch() {
    : > "$BATCH_INPUT"
    : > "$BATCH_LIBRARY_INPUT"
    rm -rf "$BATCH_CHUNK_DIR"
    mkdir -p "$BATCH_CHUNK_DIR"
    _source_root=$ROOT
    _output_root=$WORKDIR
    if [ "$HOST_OS" = windows ] && command -v cygpath >/dev/null 2>&1; then
        _source_root=$(cygpath -m "$ROOT")
        _output_root=$(cygpath -m "$WORKDIR")
    fi
    case_id=
    case_count=0

    while IFS='|' read -r kind a b c d e; do
        case "$kind" in
            ""|\#*) ;;
            case)
                [ -z "$case_id" ] || fail "$case_id has no end directive before case $a"
                case_id=$a
                case_source=$b
                main_policy=$d
                case_mode=$e
                [ "$c" = assembly ] || fail "$case_id has unsupported output mode: $c"
                [ "$case_mode" = direct ] || [ "$case_mode" = stage ] || fail "$case_id has unknown mode: $case_mode"
                case_dir="$WORKDIR/$case_id"
                rm -rf "$case_dir"
                mkdir -p "$case_dir"
                expectation_case_begin
                case_requires_stage0_mode=
                if [ "$case_mode" = stage ]; then
                    case_basename=${case_source##*/}
                    cp "$case_source" "$case_dir/$case_basename"
                    compile_source="$_output_root/$case_id/$case_basename"
                else
                    compile_source="$_source_root/$case_source"
                fi
                ;;
            requires-stage0-symbol)
                [ -n "$case_id" ] || fail "requires-stage0-symbol appears before a case"
                ;;
            requires-stage0-mode)
                [ -n "$case_id" ] || fail "requires-stage0-mode appears before a case"
                case_requires_stage0_mode=$a
                ;;
            copy)
                [ -n "$case_id" ] || fail "copy appears before a case"
                [ "$case_mode" = stage ] || fail "$case_id copy is only valid for staged cases"
                mkdir -p "$(dirname -- "$case_dir/$b")"
                cp "$a" "$case_dir/$b"
                ;;
            contains | not-contains | count-at-least)
                [ -n "$case_id" ] || fail "$kind appears before a case"
                if [ "$kind" = count-at-least ]; then
                    case "$b" in
                        "" | *[!0-9]*) fail "$case_id count-at-least [$a] needs a non-negative integer minimum, got [$b]" ;;
                    esac
                fi
                expectation_add "$kind" "$a" "$b"
                ;;
            lint-root)
                [ -n "$case_id" ] || fail "lint-root appears before a case"
                [ -n "$a" ] || fail "$case_id has an empty lint-root"
                ;;
            end)
                [ -n "$case_id" ] || fail "end appears before a case"
                if [ "$EXPECTATION_MODE" = stage1 ] && [ -n "$case_requires_stage0_mode" ]; then
                    fail "$case_id declares a stage1 blocker in fail-closed CI: $case_requires_stage0_mode"
                fi
                batch_input=$BATCH_INPUT
                [ "$main_policy" != none ] || batch_input=$BATCH_LIBRARY_INPUT
                printf '%s|%s/%s/%s.s\n' "$compile_source" "$_output_root" "$case_id" "$case_id" >> "$batch_input"
                printf '%s\n' "$main_policy" > "$case_dir/main-policy"
                case_count=$((case_count + 1))
                case_id=
                ;;
            *)
                fail "unknown manifest directive: $kind"
                ;;
        esac
    done < "$MANIFEST_INPUT"

    [ -z "$case_id" ] || fail "manifest ended before case $case_id had an end directive"
    split_compile_batch
}

# Run each assembly check as soon as its chunk is compiled. Keep the existing
# per-case logs and report failures in manifest order after the workers join.
manifest_check_chunk() {
    while IFS='|' read -r _check_src _check_asm; do
        case_id=${_check_asm##*/}
        case_id=${case_id%.s}
        case_dir="$WORKDIR/$case_id"
        read -r main_policy < "$case_dir/main-policy" || return 1
        case_expectations="$case_dir/expectations.tsv"
        case_expectation_keys="$case_dir/expectation-keys.txt"
        _check_rc=0
        (expectation_case_check) >"$case_dir/check.out" 2>"$case_dir/check.err" || _check_rc=$?
        printf '%s\n' "$_check_rc" > "$case_dir/check.status" || return 1
    done < "$1"
}

# Split BATCH_INPUT, then BATCH_LIBRARY_INPUT, into chunk files numbered
# contiguously from 0. Source transitive-LOC weights are computed once before
# splitting so executable rows are sorted heaviest-first and library rows are
# LPT-greedy bin-packed across their chunks (with a `.no-entry` marker, which
# manifest_compile_chunk turns into --no-entry) so the heaviest compiler
# modules spread evenly across workers instead of forming a straggler. Any
# executable row compiling src/main.tl is isolated into its own singleton chunk
# first so the heaviest compiler build never shares a batch process.
manifest_compute_src_weights() {
    MANIFEST_SOURCES_FILE="$WORKDIR/compile-batch-pool.sources"
    MANIFEST_WEIGHTS_FILE="$WORKDIR/compile-batch-pool.weights"
    if [ -s "$MANIFEST_INPUT" ]; then
        awk -F '|' '$1 == "case" { print $2 "|" $3 }' "$MANIFEST_INPUT" > "$MANIFEST_SOURCES_FILE"
    else
        : > "$MANIFEST_SOURCES_FILE"
    fi
    build_invariance_write_src_weights "$MANIFEST_SOURCES_FILE" "$MANIFEST_WEIGHTS_FILE" "$ROOT"
}

manifest_weight_and_sort_rows() {
    _mws_in=$1
    _mws_out=$2
    awk -F '|' -v src="$MANIFEST_SOURCES_FILE" -v weights="$MANIFEST_WEIGHTS_FILE" '
        FILENAME == src { sources[$1] = $2; has_manifest = 1; next }
        FILENAME == weights { loc[$1] = $2; next }
        {
            id = $2
            sub(/^.*[\/\\\\]/, "", id)
            sub(/\.s$/, "", id)
            s = sources[id]
            cost = (s != "" && (s in loc) && loc[s] > 0) ? loc[s] : 1
            if (has_manifest) cost += 20000
            printf "%d|%d|%s\n", cost, FNR, $0
        }
    ' "$MANIFEST_SOURCES_FILE" "$MANIFEST_WEIGHTS_FILE" "$_mws_in" |
        LC_ALL=C sort -t '|' -k1,1nr -k2,2n > "$_mws_out"
}

split_compile_batch() {
    manifest_compute_src_weights
    _split_next=0
    if [ -s "$BATCH_INPUT" ]; then
        _split_isolated="$BATCH_CHUNK_DIR/.isolated-main.txt"
        _split_regular="$BATCH_CHUNK_DIR/.regular-exec.txt"
        _split_sorted="$BATCH_CHUNK_DIR/.sorted-exec.txt"
        awk -F '|' -v iso="$_split_isolated" -v reg="$_split_regular" '
            $1 ~ /(^|[\/\\])src[\/\\]main\.tl$/ { print $0 > iso; next }
            { print $0 > reg }
        ' "$BATCH_INPUT"
        if [ -s "$_split_isolated" ]; then
            manifest_weight_and_sort_rows "$_split_isolated" "$_split_sorted"
            cut -d '|' -f 3- "$_split_sorted" > "$_split_isolated"
            split_compile_batch_rows "$_split_isolated" "$_split_next" "" 1 contiguous
            _split_next=$(find "$BATCH_CHUNK_DIR" -type f -name 'compile-batch.*.txt' | wc -l | tr -d ' ')
        fi
        if [ -s "$_split_regular" ]; then
            manifest_weight_and_sort_rows "$_split_regular" "$_split_sorted"
            cut -d '|' -f 3- "$_split_sorted" > "$_split_regular"
            split_compile_batch_rows "$_split_regular" "$_split_next" "" "$BATCH_CHUNK_SIZE" contiguous
            _split_next=$(find "$BATCH_CHUNK_DIR" -type f -name 'compile-batch.*.txt' | wc -l | tr -d ' ')
        fi
        rm -f "$_split_isolated" "$_split_regular" "$_split_sorted"
    fi
    if [ -s "$BATCH_LIBRARY_INPUT" ]; then
        split_compile_batch_rows "$BATCH_LIBRARY_INPUT" \
            "$_split_next" \
            no-entry "$BATCH_CHUNK_SIZE" lpt
    fi
}

# ROWS FIRST-CHUNK MARKER CHUNK-SIZE MODE: split ROWS into chunks numbered from
# FIRST-CHUNK, creating `<chunk>.MARKER` beside each chunk when MARKER is not
# empty. MODE is `contiguous` or `lpt`.
split_compile_batch_rows() {
    _split_rows_file=$1
    _split_first=$2
    _split_marker=$3
    _split_size=$4
    _split_mode=${5:-contiguous}
    _split_total=$(wc -l < "$_split_rows_file" | tr -d ' ')
    [ "$_split_total" -gt 0 ] || return 0
    _split_chunks=$(((_split_total + _split_size - 1) / _split_size))
    if [ "$_split_mode" = lpt ]; then
        _split_lpt_in="$BATCH_CHUNK_DIR/.lpt-weighted.txt"
        manifest_weight_and_sort_rows "$_split_rows_file" "$_split_lpt_in"
        awk -F '|' -v outdir="$BATCH_CHUNK_DIR" -v first="$_split_first" \
            -v marker="$_split_marker" -v nchunks="$_split_chunks" '
            BEGIN {
                for (b = 0; b < nchunks; b++) load[b] = 0
            }
            {
                w = $1 + 0
                best = 0
                for (b = 1; b < nchunks; b++) {
                    if (load[b] < load[best]) best = b
                }
                load[best] += w
                chunk = first + best
                path = sprintf("%s/compile-batch.%04d.txt", outdir, chunk)
                if (!opened[chunk]++) {
                    if (marker != "") {
                        printf "" > (path "." marker)
                        close(path "." marker)
                    }
                }
                print $3 "|" $4 >> path
                close(path)
            }
        ' "$_split_lpt_in"
        rm -f "$_split_lpt_in"
        return 0
    fi
    awk -v outdir="$BATCH_CHUNK_DIR" -v size="$_split_size" -v first="$_split_first" \
        -v marker="$_split_marker" '
        {
            offset = int((NR - 1) / size)
            chunk = first + offset
            path = sprintf("%s/compile-batch.%04d.txt", outdir, chunk)
            if (!opened[chunk]++) {
                if (marker != "") {
                    printf "" > (path "." marker)
                    close(path "." marker)
                }
            }
            print $0 >> path
            close(path)
        }
    ' "$_split_rows_file"
}

# Compile one chunk inside a pool worker. It touches no shared state: it leaves
# the compiler's status and, when CAP_MIB is set, the memory report of its
# bounded run in the chunk's own files, which manifest_settle_chunk reads back
# in chunk order.
manifest_compile_chunk() {
    _chunk=$1
    _chunk_index=$2
    _chunk_count=$3
    _chunk_cap=$4
    _chunk_label="batch compile manifest chunk $_chunk_index/$_chunk_count"
    : > "$_chunk.status"
    : > "$_chunk.memory"
    echo "[selfhost-compile] $_chunk_label"
    set -- "$COMPILER" compile --batch "$_chunk" --target linux-x86_64 \
        --cfg selfhost-compile-manifest \
        --stdlib-root "$ROOT/stdlib" --stdlib-root "$ROOT/src"
    if [ -f "$_chunk.no-entry" ]; then
        set -- "$@" --no-entry
    fi
    if [ -n "$_chunk_cap" ]; then
        set -- "$ROOT/scripts/run-memory-bounded.sh" \
            --limit-mib "$_chunk_cap" --report "$_chunk.memory" \
            --timeout-seconds "$MANIFEST_POOL_JOB_TIMEOUT_SECONDS" -- "$@"
    fi
    set +e
    ci_timing_run "chunk-$_chunk_index" compile \
        run_with_heartbeat_capture "$_chunk_label" \
        "$_chunk.out" "$_chunk.err" "$@"
    _chunk_rc=$?
    set -e
    printf '%s\n' "$_chunk_rc" > "$_chunk.status"
}

# Account for one compiled chunk in the parent, in chunk order. A failing
# compile fails the gate with the chunk's output; a
# chunk stopped by its memory cap or timeout, or one that left no status, is a
# resource regression and fails the gate too.
manifest_settle_chunk() {
    _chunk=$1
    _chunk_index=$2
    _chunk_count=$3
    _chunk_cap=$4
    _chunk_label="batch compile manifest chunk $_chunk_index/$_chunk_count"
    if [ ! -s "$_chunk.status" ]; then
        fail "$_chunk_label left no compile status"
    fi
    _chunk_rc=$(cat "$_chunk.status")
    if [ -n "$_chunk_cap" ]; then
        if ! bounded_pool_read_report "$_chunk.memory" "$_chunk_rc" "$_chunk_cap" "$HOST_OS"; then
            echo "stderr:" >&2
            sed 's/^/  /' "$_chunk.err" >&2 || true
            fail "$_chunk_label $BOUNDED_POOL_REPORT_FAILURE" \
                "(reason=$BOUNDED_POOL_REPORT_REASON, cap $_chunk_cap MiB," \
                "timeout $MANIFEST_POOL_JOB_TIMEOUT_SECONDS s)"
        fi
        _chunk_peak=$BOUNDED_POOL_REPORT_PEAK
        if [ "$_chunk_peak" -gt "$MANIFEST_POOL_PEAK_BYTES" ]; then
            MANIFEST_POOL_PEAK_BYTES=$_chunk_peak
            MANIFEST_POOL_PEAK_LABEL="chunk-$_chunk_index"
        fi
    fi
    if [ "$_chunk_rc" -ne 0 ]; then
        echo "stdout:" >&2
        sed 's/^/  /' "$_chunk.out" >&2
        echo "stderr:" >&2
        sed 's/^/  /' "$_chunk.err" >&2
        fail "$_chunk_label exited $_chunk_rc in $EXPECTATION_MODE mode"
    fi
}

# Set the chunk file of pool job `chunk-N` (the file suffix counts from 0).
# Keep path formatting in this shell: workers and settlement need the same path
# several times, and command substitution would fork for each use on Windows.
manifest_chunk_path() {
    _manifest_chunk_number=$(($1 - 1))
    case $_manifest_chunk_number in
        ?) _manifest_chunk_number=000$_manifest_chunk_number ;;
        ??) _manifest_chunk_number=00$_manifest_chunk_number ;;
        ???) _manifest_chunk_number=0$_manifest_chunk_number ;;
    esac
    MANIFEST_CHUNK_PATH="$BATCH_CHUNK_DIR/compile-batch.$_manifest_chunk_number.txt"
}

# The pool's job callback (see lib-bounded-pool.sh). Timing rows go to a
# private file per job; manifest_merge_pool_timing publishes them in queue
# order, so the rows do not depend on scheduling.
bounded_pool_run_job() {
    _pool_job=$1
    _pool_cap=$2
    [ "$MANIFEST_POOL_ENFORCE_CAPS" -eq 1 ] || _pool_cap=
    case "$_pool_job" in
        chunk-[1-9]*) ;;
        *)
            echo "[selfhost-compile] pool job names no chunk: $_pool_job" >&2
            return 1
            ;;
    esac
    _pool_index=${_pool_job#chunk-}
    if ci_timing_enabled; then
        TYPELISP_CI_TIMING_FILE="$MANIFEST_POOL_DIR/timing/$_pool_job.tsv"
    fi
    manifest_chunk_path "$_pool_index"
    _pool_chunk_path=$MANIFEST_CHUNK_PATH
    manifest_compile_chunk "$_pool_chunk_path" \
        "$_pool_index" "$batch_chunk_count" "$_pool_cap" || return 1
    read -r _pool_chunk_rc < "$_pool_chunk_path.status" || return 1
    if [ -n "$_pool_cap" ] && ! bounded_pool_read_report \
        "$_pool_chunk_path.memory" "$_pool_chunk_rc" "$_pool_cap" "$HOST_OS"; then
        echo "[selfhost-compile] batch compile manifest chunk $_pool_index/$batch_chunk_count $BOUNDED_POOL_REPORT_FAILURE" \
            "(reason=$BOUNDED_POOL_REPORT_REASON, reported-exit=$BOUNDED_POOL_REPORT_EXIT_CODE)" >&2
        sed 's/^/  /' "$_pool_chunk_path.err" >&2 || true
        return 1
    fi
    if [ "$MANIFEST_CHECK_EXPECTATIONS" -eq 1 ] && [ "$_pool_chunk_rc" -eq 0 ]; then
        manifest_check_chunk "$_pool_chunk_path"
    fi
}

# Publish the jobs' private timing rows in chunk order. A passing pool requires
# a row from every job; a failing one still publishes what ran.
manifest_merge_pool_timing() {
    ci_timing_enabled || return 0
    while IFS='|' read -r _merge_job _merge_cap; do
        _merge_rows="$MANIFEST_POOL_DIR/timing/$_merge_job.tsv"
        if [ -s "$_merge_rows" ]; then
            cat "$_merge_rows" >> "$TYPELISP_CI_TIMING_FILE"
        elif [ "$1" = required ]; then
            fail "batch compile manifest pool job published no timing row: $_merge_job"
        fi
    done < "$WORKDIR/compile-batch-pool.queue"
}

manifest_order_dispatch() {
    _dispatch_sources="$WORKDIR/compile-batch-pool.sources"
    _dispatch_weights="$WORKDIR/compile-batch-pool.weights"
    _dispatch_rank="$WORKDIR/compile-batch-pool.rank"
    if [ ! -f "$_dispatch_sources" ] || [ ! -f "$_dispatch_weights" ]; then
        manifest_compute_src_weights
    fi
    awk -F '|' -v src="$_dispatch_sources" -v weights="$_dispatch_weights" \
        -v cap="$MANIFEST_POOL_CHUNK_CAP_MIB" '
        FILENAME == src { sources[$1] = $2; has_manifest = 1; next }
        FILENAME == weights { loc[$1] = $2; next }
        FNR == 1 { ++chunk }
        {
            id = $2
            sub(/^.*[\/\\\\]/, "", id)
            sub(/\.s$/, "", id)
            cost = loc[sources[id]]
            total[chunk] += (cost > 0 ? cost : 1) + (has_manifest ? 20000 : 0)
        }
        END {
            for (i = 1; i <= chunk; i++) print total[i] "|" i "|chunk-" i "|" cap
        }
    ' "$_dispatch_sources" "$_dispatch_weights" "$BATCH_CHUNK_DIR"/compile-batch.*.txt > "$_dispatch_rank"
    LC_ALL=C sort -t '|' -k1,1nr -k2,2n "$_dispatch_rank" |
        cut -d '|' -f 3,4 > "$WORKDIR/compile-batch-pool.dispatch"
}

run_compile_batch() {
    batch_chunk_count=$(find "$BATCH_CHUNK_DIR" -type f -name 'compile-batch.*.txt' | wc -l | tr -d ' ')
    if [ "$batch_chunk_count" -eq 0 ]; then
        fail "batch compile manifest has no chunks"
    fi
    _pool_budget=$MANIFEST_POOL_BUDGET_MIB
    echo "[selfhost-compile] batch compile manifest ($batch_chunk_count chunk(s), size $BATCH_CHUNK_SIZE)"
    echo "[selfhost-compile] batch pool: $MANIFEST_POOL_WORKERS worker(s), $_pool_budget MiB aggregate budget, $MANIFEST_POOL_CHUNK_CAP_MIB MiB per chunk"
    MANIFEST_POOL_DIR="$WORKDIR/compile-batch-pool"
    _pool_queue="$WORKDIR/compile-batch-pool.queue"
    : > "$_pool_queue"
    _queue_index=0
    for batch_chunk in "$BATCH_CHUNK_DIR"/compile-batch.*.txt; do
        [ -f "$batch_chunk" ] || fail "batch compile manifest chunk is missing: $batch_chunk"
        _queue_index=$((_queue_index + 1))
        manifest_chunk_path "$_queue_index"
        [ "$batch_chunk" = "$MANIFEST_CHUNK_PATH" ] ||
            fail "batch compile manifest chunks are not numbered contiguously: $batch_chunk"
        printf 'chunk-%s|%s\n' "$_queue_index" "$MANIFEST_POOL_CHUNK_CAP_MIB" >> "$_pool_queue"
    done
    manifest_order_dispatch
    bounded_pool_init "$MANIFEST_POOL_DIR" "$_pool_budget" "$WORKDIR/compile-batch-pool.dispatch" ||
        fail "batch compile manifest pool could not start"
    mkdir -p "$MANIFEST_POOL_DIR/timing"
    ci_timing_set_now_ms
    _pool_started=$CI_TIMING_NOW_MS
    bounded_pool_start "$MANIFEST_POOL_DIR" "$MANIFEST_POOL_WORKERS"
    if ! bounded_pool_join "$MANIFEST_POOL_DIR"; then
        manifest_merge_pool_timing available
        fail "batch compile manifest pool did not complete every chunk"
    fi
    ci_timing_set_now_ms
    _pool_wall_ms=$((CI_TIMING_NOW_MS - _pool_started))
    manifest_merge_pool_timing required
    _settle_index=0
    while IFS='|' read -r _settle_job _settle_cap; do
        _settle_index=$((_settle_index + 1))
        [ "$MANIFEST_POOL_ENFORCE_CAPS" -eq 1 ] || _settle_cap=
        manifest_chunk_path "$_settle_index"
        manifest_settle_chunk "$MANIFEST_CHUNK_PATH" \
            "$_settle_index" "$batch_chunk_count" "$_settle_cap"
    done < "$_pool_queue"
    if [ -n "$MANIFEST_POOL_PEAK_LABEL" ]; then
        echo "[selfhost-compile] batch pool compiled $batch_chunk_count chunk(s) in $_pool_wall_ms ms;" \
            "largest chunk peak $((MANIFEST_POOL_PEAK_BYTES / 1048576)) MiB ($MANIFEST_POOL_PEAK_LABEL)"
    else
        echo "[selfhost-compile] batch pool compiled $batch_chunk_count chunk(s) in $_pool_wall_ms ms"
    fi
}

prepare_compile_batch
MANIFEST_CHECK_EXPECTATIONS=1
run_compile_batch

while IFS='|' read -r kind case_id _rest; do
    [ "$kind" = case ] || continue
    case_dir="$WORKDIR/$case_id"
    if ! read -r _exp_rc < "$case_dir/check.status"; then
        fail "$case_id expectation worker left no status"
    fi
    if [ "$_exp_rc" -ne 0 ]; then
        cat "$case_dir/check.err" >&2 || true
        exit 1
    fi
done < "$MANIFEST_INPUT"

echo "selfhost compile manifest passed: $case_count case(s) ($EXPECTATION_MODE mode)"
