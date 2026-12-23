#!/usr/bin/env sh
set -eu

# verify-ir-exec.sh - run optimizer IR before and after every pass (C436).
#
# The supplied compiler is the profile CLI verify-compile-profile.sh builds with
# `--cfg ir-exec` (src/compiler_ir_exec.tl). It compiles the programs of
# tests/fixtures/ir-exec/programs.txt in one batch and reports every pass that
# changes what a function does. The gate fails on
#   - such a report (an alarm);
#   - a program that does not compile;
#   - a check that did not run: a planted fault raises no alarm, a program has
#     no summary, or the summaries add up to less than the floors below.
# Programs are listed for the functions they add: stdlib code that several
# programs share is checked again in each.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

GATE_FAIL_PREFIX='[ir-exec] '
. "$ROOT/scripts/lib-gate.sh"

# About half of what the list gives today. An optimizer change that moves a
# total below its floor needs more programs, not a lower floor.
MIN_COMPARISONS=4500
MIN_KNOWN_INPUTS=740000

COMPILER=${1:-${TYPELISP_BIN:-}}
[ -n "$COMPILER" ] || fail "usage: $0 <compiler built with --cfg ir-exec>"
gate_compiler_absolute
gate_require_compiler

PROGRAMS=tests/fixtures/ir-exec/programs.txt
PLANTED=tests/fixtures/ir-exec/planted_fault.tl
WORKDIR="$ROOT/target/ir-exec-verify"
rm -rf "${WORKDIR:?}"
mkdir -p "$WORKDIR/out"

# compile_checked MODE NAME ARGS...: compile with TYPELISP_IR_EXEC=MODE and set
# STATUS. The report lines go to NAME.report.
compile_checked() {
    _mode=$1
    _name=$2
    shift 2
    STATUS=0
    TYPELISP_IR_EXEC=$_mode "$COMPILER" compile "$@" --opt-level 2 --no-prebuilt-stdlib \
        > "$WORKDIR/$_name.stdout" 2> "$WORKDIR/$_name.stderr" || STATUS=$?
    grep '^ir-exec|' "$WORKDIR/$_name.stderr" > "$WORKDIR/$_name.report" || true
}

# show_failure NAME: the compile's diagnostics without the profile rows and summaries.
show_failure() {
    cat "$WORKDIR/$1.stdout" "$WORKDIR/$1.stderr" | grep -v '^compile-.*|\|^ir-exec|SUMMARY\|^$' | tail -n 40 >&2 || true
}

# A planted fault must stop the compile (status 3) and name its pass.
compile_checked 1 planted "$PLANTED" -o "$WORKDIR/out/planted.s"
if [ "$STATUS" -ne 3 ] ||
    ! grep '^ir-exec|ALARM|[^|]*ir-exec-planted-fault|[^|]*|planted_fault|' "$WORKDIR/planted.report" > /dev/null; then
    show_failure planted
    fail "the planted fault raised no alarm (status $STATUS): the check is broken or not in $COMPILER"
fi

# One process for all programs: PROGRAM|ASSEMBLY rows.
grep -v '^#' "$PROGRAMS" | awk -v out="$WORKDIR/out" 'NF { print $1 "|" out "/" ++n ".s" }' > "$WORKDIR/batch"
[ -s "$WORKDIR/batch" ] || fail "$PROGRAMS lists no program"
compile_checked report programs --batch "$WORKDIR/batch"

# The batch stops at the first program that does not compile, so the summaries
# count the programs before it. Name the program in front of its alarms.
awk -F '|' '
    NR == FNR { program[++programs] = $1; next }
    $2 == "SUMMARY" {
        done++
        for (i = 3; i <= NF; i++) if (split($i, field, "=") == 2) sum[field[1]] += field[2]
    }
    $2 == "ALARM" { print program[done + 1] ": " $0 > alarms }
    END {
        printf "%d %d %d %d %d %d\n", programs, done, sum["functions"], sum["comparisons"], sum["inputs"] - sum["unknown"], sum["alarms"]
    }
' alarms="$WORKDIR/alarms.txt" "$WORKDIR/batch" "$WORKDIR/programs.report" > "$WORKDIR/totals"
read -r programs checked functions comparisons known alarms < "$WORKDIR/totals"

if [ -s "$WORKDIR/alarms.txt" ]; then
    cat "$WORKDIR/alarms.txt" >&2
    cat >&2 <<'EOF'
Each line: function, pass before, suspected pass, input, first difference.
cmp_sink, gep_split and inlining are not observed: one that ran between the two
passes can be the cause instead. Reproduce it with the whole list, because the
inputs depend on what was compiled before:
  ci-verify.sh --gates stage2-ir-exec (in scripts/)
The check can be wrong. Confirm a wrong pass with a program that gives a wrong
result. If the pass is right, correct src/compiler_ir_exec.tl; a program leaves
the list only with an issue that names its false alarm.
EOF
    fail "a pass seems to change what a function does"
fi
[ "$alarms" -eq 0 ] || fail "the summaries count $alarms alarms, but no alarm line was found in $WORKDIR/programs.stderr"
if [ "$STATUS" -ne 0 ] || [ "$checked" -ne "$programs" ]; then
    show_failure programs
    fail "status $STATUS after $checked of $programs programs"
fi
[ "$comparisons" -ge "$MIN_COMPARISONS" ] && [ "$known" -ge "$MIN_KNOWN_INPUTS" ] ||
    fail "the check hardly ran: $comparisons comparisons (at least $MIN_COMPARISONS), $known inputs with a verdict (at least $MIN_KNOWN_INPUTS)"

echo "[ir-exec] ok: $programs programs, $functions functions, $comparisons comparisons, $known inputs with a verdict"
