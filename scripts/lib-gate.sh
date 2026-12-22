#!/usr/bin/env sh

# lib-gate.sh - boilerplate shared by gate scripts.
#
# Source it (not exec) after setting ROOT: `. "$ROOT/scripts/lib-gate.sh"`.
# POSIX sh only.

# fail MESSAGE...
#   Print GATE_FAIL_PREFIX (set it before sourcing; empty by default) and
#   MESSAGE to stderr, then exit 1.
fail() {
    printf '%s%s\n' "${GATE_FAIL_PREFIX-}" "$*" >&2
    exit 1
}

# gate_compiler
#   Set COMPILER to TYPELISP_BIN. Local runs that leave it unset fetch the
#   published stage0 (CI always passes the compiler under test).
gate_compiler() {
    if [ -n "${TYPELISP_BIN:-}" ]; then
        COMPILER=$TYPELISP_BIN
    else
        . "$ROOT/scripts/lib-stage0.sh"
        COMPILER=$(resolve_stage0_compiler "$ROOT") || exit 1
    fi
}

# gate_compiler_absolute
#   Resolve a relative COMPILER against ROOT.
gate_compiler_absolute() {
    case "$COMPILER" in
        /* | [A-Za-z]:[/\\]*) ;;
        *) COMPILER="$ROOT/$COMPILER" ;;
    esac
}

# gate_require_compiler
#   Exit unless COMPILER is executable.
gate_require_compiler() {
    if [ ! -x "$COMPILER" ]; then
        echo "typelisp compiler is not executable: $COMPILER" >&2
        exit 1
    fi
}

# These fixtures exercise SHA-256's cfg test state fault-injection helpers.
GATE_STDLIB_TEST_CFG_FILES='stdlib/tests/crypto_hmac_sha256_api.tl stdlib/tests/net_tls_transcript_api.tl'

gate_stdlib_needs_test_cfg() {
    case " $GATE_STDLIB_TEST_CFG_FILES " in
        *" $1 "*) return 0 ;;
        *) return 1 ;;
    esac
}

# unflagged_first_difference FLAGGED UNFLAGGED
#   Print the first line on which two assembly files differ.
unflagged_first_difference() {
    awk -v a="$1" -v b="$2" 'BEGIN {
        do { n++; x = (getline p < a); y = (getline q < b) } while (x > 0 && y > 0 && p == q)
        print "  first differing assembly line: " n
        print "    flagged:   " (x > 0 ? p : "(end of file)")
        print "    unflagged: " (y > 0 ? q : "(end of file)")
    }'
}

# unflagged_commands FLAGGED UNFLAGGED COMPILER compile SOURCE [FLAG...]
#   Print how to repeat the comparison from the repository root. A fuzzer whose
#   work files are gone sets UNFLAGGED_REPRO to the command that remakes them.
unflagged_commands() {
    [ -z "${UNFLAGGED_REPRO:-}" ] || { echo "  $UNFLAGGED_REPRO"; return 0; }
    _uc_flagged=$1
    _uc_plain=$2
    shift 2
    echo "  $* --verify-ir -o $_uc_flagged"
    echo "  $* -o $_uc_plain"
}

# unflagged_same FLAGGED COMPILER compile SOURCE [FLAG...]
#   Users compile without --verify-ir, which must not change the output. Run
#   the command without the flag and require FLAGGED's exact assembly.
unflagged_same() {
    _us_flagged=$1
    _us_plain=${1%.s}.unflagged.s
    shift
    _us_rc=0
    "$@" -o "$_us_plain" > "$_us_plain.log" 2>&1 || _us_rc=$?
    if [ "$_us_rc" -eq 0 ] && [ -s "$_us_plain" ] && cmp -s "$_us_flagged" "$_us_plain"; then
        rm -f "$_us_plain" "$_us_plain.log"
        return 0
    fi
    echo "--verify-ir changes the output (exit $_us_rc without it). This is a compiler bug, not a flaky test:"
    unflagged_commands "$_us_flagged" "$_us_plain" "$@"
    [ "$_us_rc" -eq 0 ] || tail -n 40 "$_us_plain.log" | sed 's/^/  | /'
    [ ! -s "$_us_plain" ] || unflagged_first_difference "$_us_flagged" "$_us_plain"
    return 1
}

# flagged_reject_same RC STDERR COMPILER compile SOURCE [FLAG...]
#   The rejecting command run with --verify-ir must exit RC with the exact
#   diagnostics in the file STDERR (NAME.err).
flagged_reject_same() {
    _fr_want=$1
    _fr_err=$2
    _fr_out=${2%.err}.flagged
    shift 2
    _fr_rc=0
    "$@" --verify-ir -o "$_fr_out.s" > "$_fr_out.out" 2> "$_fr_out.err" || _fr_rc=$?
    [ "$_fr_rc" -ne "$_fr_want" ] || ! cmp -s "$_fr_err" "$_fr_out.err" || return 0
    echo "--verify-ir changes the rejection (exit $_fr_rc with it, $_fr_want without). This is a compiler bug, not a flaky test:"
    unflagged_commands "$_fr_out.s" "$_fr_out.s" "$@"
    diff "$_fr_err" "$_fr_out.err" | head -n 4
    return 1
}
