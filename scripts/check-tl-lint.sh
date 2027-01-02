#!/usr/bin/env sh
set -eu

# check-tl-lint.sh - repository TypeLisp lint gate.
#
# Local usage:
#   scripts/check-tl-lint.sh
#   TYPELISP_BIN=./target/stage0/typelisp scripts/check-tl-lint.sh
#
# The public `typelisp lint` command is warn-only by default so cleanup can
# happen in normal reviewable slices. This gate opts into enforcing mode.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

. "$ROOT/scripts/lib-ci-timing.sh"

case "$(uname -s)" in
    Linux* | MINGW* | MSYS* | CYGWIN*) LINT_POOL_DEFAULT_BUDGET_MIB=5888 ;;
    *)
        echo "TypeLisp lint check is unsupported on this host" >&2
        exit 1
        ;;
esac

. "$ROOT/scripts/lib-gate.sh"
gate_compiler
gate_compiler_absolute
gate_require_compiler
BOUNDED_POOL_LABEL=tl-lint
. "$ROOT/scripts/lib-bounded-pool.sh"

LINT_WORKERS=${TYPELISP_LINT_WORKERS:-4}
case "$LINT_WORKERS" in
    1 | 2 | 3 | 4 | 5 | 6 | 7 | 8) ;;
    *)
        echo "invalid TYPELISP_LINT_WORKERS: $LINT_WORKERS (expected 1-8)" >&2
        exit 2
        ;;
esac
if [ "${TYPELISP_LINT_WORKERS+x}" != x ] && [ "${BOOTSTRAP_JOBS:-}" = 1 ]; then
    LINT_WORKERS=1
fi

WORKDIR="$ROOT/target/tl-lint-check"
rm -rf "$WORKDIR"
mkdir -p "$WORKDIR"

FILES="$WORKDIR/files.txt"
CURRENT_SYNTAX_FILES="$WORKDIR/current-syntax-files.txt"
FILTERED_FILES="$WORKDIR/files.filtered"
ACTUAL="$WORKDIR/findings.actual"
STDOUT="$WORKDIR/lint.stdout"
STDERR="$WORKDIR/lint.stderr"

# A local scripts/ci-affected.sh --run whose change leaves src/, stdlib/ and
# scripts/ alone lints only the files it touches (scripts/lib-ci-local.sh).
. "$ROOT/scripts/lib-ci-local.sh"
TL_LINT_SCOPED=0
if ci_local_scope_active; then
    TL_LINT_SCOPED=1
fi

# Lint every tracked or untracked nonignored TypeLisp source that is expected
# to parse as a source unit. The excluded paths are fixture harness inputs rather
# than direct source units:
#   - tests/format_golden/ intentionally preserves formatter fixture text.
#   - tests/safety/ includes intentional check-fail/runtime-trap corpus inputs.
git ls-files --cached --others --exclude-standard -- '*.tl' \
    | while IFS= read -r tl_file; do
        if [ -f "$tl_file" ]; then printf '%s\n' "$tl_file"; fi
    done \
    | grep -v '^tests/format_golden/' \
    | grep -v '^tests/safety/' \
    | sort > "$FILES"

if [ "$TL_LINT_SCOPED" -eq 1 ]; then
    ci_local_scope_filter "$FILES" "$FILTERED_FILES"
    ci_local_scope_report tl-lint "$FILTERED_FILES" "$FILES"
    mv "$FILTERED_FILES" "$FILES"
    if [ ! -s "$FILES" ]; then
        echo "TypeLisp lint check passed: the local change touches no linted TypeLisp source."
        exit 0
    fi
fi

: > "$CURRENT_SYNTAX_FILES"

# Some integration fixtures intentionally land in the same PR as parser support
# for their source syntax. The seed lint pass runs before the branch compiler is
# built; defer those files only when the selected compiler cannot parse the new
# syntax. The later fresh-selfhost lint pass uses the branch compiler and covers
# them normally.
if grep -F -x 'tests/integration/struct_field_set.tl' "$FILES" >/dev/null 2>&1; then
    printf '%s\n' 'tests/integration/struct_field_set.tl' >> "$CURRENT_SYNTAX_FILES"
fi

compiler_supports_struct_field_set_lint() {
    probe="$WORKDIR/struct-field-set-probe.tl"
    cat > "$probe" <<'EOF'
(defstruct Pair
  (x i64)
  (y i64))

(define (main) : i64
  (let
    [p : Pair (Pair 1 2)]
    (begin
      (set! p.x 3)
      p.x)))
EOF
    "$COMPILER" lint "$probe" > "$WORKDIR/struct-field-set-probe.stdout" 2> "$WORKDIR/struct-field-set-probe.stderr"
}

if [ -s "$CURRENT_SYNTAX_FILES" ] && ! compiler_supports_struct_field_set_lint; then
    grep -F -x -v -f "$CURRENT_SYNTAX_FILES" "$FILES" > "$FILTERED_FILES"
    mv "$FILTERED_FILES" "$FILES"
    deferred_count=$(wc -l < "$CURRENT_SYNTAX_FILES" | tr -d ' ')
    echo "Deferring TypeLisp lint for $deferred_count current-syntax file(s) until the fresh selfhost lint pass."
fi

if [ ! -s "$FILES" ]; then
    echo "no TypeLisp source files selected for lint check" >&2
    exit 1
fi

count=$(wc -l < "$FILES" | tr -d ' ')
LINT_BATCH_SIZE=${TYPELISP_LINT_BATCH_SIZE-64}
case "$LINT_BATCH_SIZE" in
    '' | *[!0-9]*)
        echo "TYPELISP_LINT_BATCH_SIZE must be a positive integer" >&2
        exit 2 ;;
esac
if ! [ "$LINT_BATCH_SIZE" -gt 0 ] 2>/dev/null; then
    echo "TYPELISP_LINT_BATCH_SIZE must be a positive integer" >&2
    exit 2
fi
src_count=$(awk '/^src\// { count++ } END { print count + 0 }' "$FILES")
echo "Linting TypeLisp sources for $count file(s) in batches of $LINT_BATCH_SIZE."

SRC_CORE_TLI=
SRC_CORE_TEST_TLI=
# The published seed can predate lint's TLI option. Fresh selfhost lint
# uses the checked interfaces when enough source files share their cost.
if [ "$src_count" -ge 64 ] &&
    "$COMPILER" lint --help 2>&1 | grep -q -F -- '--extra-tli <file>'; then
    SRC_CORE_TLI="$WORKDIR/src_core.tli"
    SRC_CORE_TEST_TLI="$WORKDIR/src_core_test.tli"
fi

emit_src_core_tli() {
    _tli_output=$1
    shift
    ci_timing_run "$(basename "$_tli_output")" emit-tli \
        "$COMPILER" compile src/main.tl --emit-tli -o "$_tli_output" \
            --stdlib-root "$ROOT/stdlib" --stdlib-root "$ROOT/src" "$@"
}

# Keep lint processes bounded. The lint command checks each explicit source
# independently, so chunking preserves coverage while releasing compiler heap
# state between batches on memory-constrained CI hosts. Materialize the same
# ordered chunks so opt-in timing can attribute individual outliers.
# Compiler importers outside src/ need the same import root and target as their builds.
LINT_CHUNK_DIR="$WORKDIR/chunks"
rm -rf "$LINT_CHUNK_DIR"
mkdir -p "$LINT_CHUNK_DIR"
LINT_INLINE_TEST_FILES="$WORKDIR/inline-test-files.txt"
: > "$LINT_INLINE_TEST_FILES"
if [ -n "$SRC_CORE_TLI" ]; then
    # Lint enables test cfg when the parsed file declares an inline test.
    # Include any test token, even in comments or strings, so unusual
    # whitespace before or after a declaration head cannot miss the bundle.
    grep_status=0
    git grep --untracked -l -w -e test -- '*.tl' > "$LINT_INLINE_TEST_FILES" || grep_status=$?
    [ "$grep_status" -le 1 ] || exit "$grep_status"
fi
awk -v outdir="$LINT_CHUNK_DIR" -v size="$LINT_BATCH_SIZE" -v tli="$SRC_CORE_TLI" -v test_files="$GATE_STDLIB_TEST_CFG_FILES" '
    BEGIN {
        n = split(test_files, paths, " ")
        for (i = 1; i <= n; i++) test_cfg_files[paths[i]] = 1
    }
    FILENAME == ARGV[1] { inline_tests[$0] = 1; next }
    {
        source_rules = ($0 ~ /^src\//)
        windows_compiler_consumer = ($0 == "tests/fixtures/archive_cancel_windows.tl")
        compiler_consumer = ($0 == "tools/build-stdlib-sysroot/main.tl" ||
                             $0 == "tools/linker-bench/driver.tl" ||
                             $0 == "tests/integration/compiler_arena_debug.tl" ||
                             windows_compiler_consumer)
        test_cfg = ($0 in test_cfg_files)
        test_tli = (!windows_compiler_consumer && tli != "" && (source_rules || compiler_consumer) &&
                    (test_cfg || $0 in inline_tests))
        # Keep test-interface batches narrow to bound the hydrated graph and
        # leave enough independent chunks to occupy the pool.
        chunk_size = (test_tli && size > 32 ? 32 : size)
        # These compiler integration tests load larger test-only dependency
        # graphs in addition to the compiler interfaces.
        large = (tli != "" && ($0 ~ /^src\/tests\/(backend_|compiler_(codegen_|copy_env_|ctfe_|driver_|package_|semantic_|spmd_))/ ||
                               $0 ~ /^src\/test_cli_core/))
        group = windows_compiler_consumer ? 4 : 2 * large + test_tli
        if (count[group] == 0 || count[group] == chunk_size || source_rules != previous_rules[group] ||
            compiler_consumer != previous_consumer[group] || test_cfg != previous_test_cfg[group]) {
            if (count[group] != 0) close(paths_by_group[group])
            count[group] = 0
            paths_by_group[group] = sprintf("%s/lint.%04d.txt", outdir, ++chunk)
            path = paths_by_group[group]
            if (compiler_consumer) {
                print "" > (path ".compiler")
                close(path ".compiler")
            }
            if (windows_compiler_consumer) {
                print "" > (path ".windows")
                close(path ".windows")
            }
            if (large) {
                print "" > (path ".large")
                close(path ".large")
            }
            if (test_tli) {
                print "" > (path ".test-tli")
                close(path ".test-tli")
            }
        }
        print $0 >> paths_by_group[group]
        count[group]++
        previous_rules[group] = source_rules
        previous_consumer[group] = compiler_consumer
        previous_test_cfg[group] = test_cfg
    }
' "$LINT_INLINE_TEST_FILES" "$FILES"

: > "$STDOUT"
: > "$STDERR"

LINT_POOL_DIR="$WORKDIR/pool"
LINT_POOL_QUEUE="$WORKDIR/pool.queue"
LINT_POOL_CHUNKS="$WORKDIR/pool-chunks"
: > "$LINT_POOL_CHUNKS"

# Produce both compiler interfaces first. Within the dependent work,
# prioritize larger chunks while independent stdlib and fixture jobs fill
# spare capacity.
LINT_POOL_BUDGET_MIB=${TYPELISP_LINT_BUDGET_MIB:-$LINT_POOL_DEFAULT_BUDGET_MIB}
case "$LINT_POOL_BUDGET_MIB" in
    '' | *[!0-9]* | 0*)
        echo "TYPELISP_LINT_BUDGET_MIB must be a positive integer" >&2
        exit 2
        ;;
esac
LINT_SRC_CAP_MIB=1280
if [ "$LINT_SRC_CAP_MIB" -gt "$LINT_POOL_BUDGET_MIB" ]; then
    LINT_SRC_CAP_MIB=$LINT_POOL_BUDGET_MIB
fi
LINT_LARGE_CAP_MIB=1792
if [ "$LINT_LARGE_CAP_MIB" -gt "$LINT_POOL_BUDGET_MIB" ]; then
    LINT_LARGE_CAP_MIB=$LINT_POOL_BUDGET_MIB
fi
LINT_WINDOWS_CAP_MIB=2048
if [ "$LINT_WINDOWS_CAP_MIB" -gt "$LINT_POOL_BUDGET_MIB" ]; then
    LINT_WINDOWS_CAP_MIB=$LINT_POOL_BUDGET_MIB
fi
LINT_OTHER_CAP_MIB=512
if [ "$LINT_OTHER_CAP_MIB" -gt "$LINT_POOL_BUDGET_MIB" ]; then
    LINT_OTHER_CAP_MIB=$LINT_POOL_BUDGET_MIB
fi
LINT_TLI_NEED=-
: > "$LINT_POOL_QUEUE"
if [ -n "$SRC_CORE_TLI" ]; then
    LINT_TLI_NEED=compiler-interface
    # The two emits run sequentially. Ordinary compiler consumers can start
    # alongside the test emit when their reservations fit the pool.
    LINT_EMIT_CAP_MIB=3328
    if [ "$LINT_EMIT_CAP_MIB" -gt "$LINT_POOL_BUDGET_MIB" ]; then
        LINT_EMIT_CAP_MIB=$LINT_POOL_BUDGET_MIB
    fi
    printf '%s|%s\n' "$LINT_TLI_NEED" "$LINT_EMIT_CAP_MIB" >> "$LINT_POOL_QUEUE"
    printf 'compiler-interface-test|%s|%s\n' "$LINT_EMIT_CAP_MIB" "$LINT_TLI_NEED" >> "$LINT_POOL_QUEUE"
fi
LINT_TEST_TLI_NEED=compiler-interface-test

for lint_chunk in "$LINT_CHUNK_DIR"/lint.*.txt; do
    [ -f "$lint_chunk" ] || continue
    chunk_id=${lint_chunk##*/}
    chunk_id=${chunk_id%.txt}
    chunk_is_src=0
    while IFS= read -r lint_source; do
        [ -n "$lint_source" ] || continue
        case "$lint_source" in
            src/*) chunk_is_src=1; break ;;
        esac
    done < "$lint_chunk"
    if [ -f "$lint_chunk.windows" ]; then
        # Source-only compiler consumers use the compiler reservation without a TLI dependency.
        printf '3|%s|%s|none|%s\n' "$chunk_id" "$LINT_WINDOWS_CAP_MIB" "$lint_chunk" >> "$LINT_POOL_CHUNKS"
    elif [ "$chunk_is_src" -eq 1 ] ||
        { [ -f "$lint_chunk.compiler" ] && [ -n "$SRC_CORE_TLI" ]; }; then
        chunk_cap=$LINT_SRC_CAP_MIB
        chunk_tier=3
        chunk_need=$LINT_TLI_NEED
        if [ -f "$lint_chunk.large" ]; then
            chunk_cap=$LINT_LARGE_CAP_MIB
            chunk_tier=2
        fi
        if [ -f "$lint_chunk.test-tli" ]; then
            chunk_cap=$LINT_LARGE_CAP_MIB
            chunk_tier=1
            chunk_need=$LINT_TEST_TLI_NEED
        fi
        printf '%s|%s|%s|%s|%s\n' "$chunk_tier" "$chunk_id" "$chunk_cap" "$chunk_need" "$lint_chunk" >> "$LINT_POOL_CHUNKS"
    else
        printf '4|%s|%s|none|%s\n' "$chunk_id" "$LINT_OTHER_CAP_MIB" "$lint_chunk" >> "$LINT_POOL_CHUNKS"
    fi
done
# Start test consumers early so their larger dependency graphs drain alongside
# the ordinary compiler chunks. LPT-order each tier by the chunk's total
# source line count (ties by chunk id), counting lines in one awk pass with no
# per-file shell forks; "none" marks records without a needs field.
awk -F '|' '
    function chunk_lines(list,   line, source, n) {
        n = 0
        while ((getline source < list) > 0) {
            while ((getline line < source) > 0) n++
            close(source)
        }
        close(list)
        return n
    }
    {
        printf "%s|%d|%s|%s|%s\n", $1, chunk_lines($5), $2, $3, $4
    }
' "$LINT_POOL_CHUNKS" |
    LC_ALL=C sort -t '|' -k1,1n -k2,2nr -k3,3 |
    awk -F '|' '{
        if ($5 == "none") print $3 "|" $4
        else print $3 "|" $4 "|" $5
    }' >> "$LINT_POOL_QUEUE"

# lint_target_flags TARGET: the target and cfg flags of a windows or linux lint.
lint_target_flags() {
    case "$1" in
        windows) echo --target windows-x86_64 --cfg windows --cfg target-windows --cfg os-windows ;;
        linux) echo --target linux-x86_64 --cfg linux --cfg unix --cfg target-linux --cfg os-linux ;;
    esac
}

# lint_chunk_pass TARGET OUT ERR ARG...: lint one chunk for TARGET (host or windows).
lint_chunk_pass() {
    _pass_target=$1
    _pass_out=$2
    _pass_err=$3
    shift 3
    _pass_tli=
    _pass_test_tli=
    case "$_pass_target" in
        windows | linux)
            # shellcheck disable=SC2046
            set -- $(lint_target_flags "$_pass_target") "$@"
            ;;
        *)
            _pass_tli=$SRC_CORE_TLI
            _pass_test_tli=$SRC_CORE_TEST_TLI
            ;;
    esac
    if [ -n "$_pass_tli" ] &&
        { [ "$_src_rules" -eq 1 ] || [ -f "$_lint_chunk.compiler" ]; }; then
        if [ -f "$_lint_chunk.test-tli" ]; then
            set -- --extra-tli "$_pass_test_tli" "$@"
        fi
        set -- --extra-tli "$_pass_tli" "$@"
    fi
    _pass_status=0
    ci_timing_run "$_chunk_id" lint \
        "$COMPILER" lint --format flat --check "$@" \
            > "$_pass_out" 2> "$_pass_err" || _pass_status=$?
    return "$_pass_status"
}

bounded_pool_run_job() {
    _chunk_id=$1
    if [ "$_chunk_id" = compiler-interface ]; then
        . "$ROOT/scripts/lib-src-core-tli.sh"
        if src_core_tli_restore "$COMPILER" "$SRC_CORE_TLI" 2>/dev/null; then
            echo "Reusing build-invariance src_core.tli for lint."
            return 0
        fi
        emit_src_core_tli "$SRC_CORE_TLI"
        return "$?"
    fi
    if [ "$_chunk_id" = compiler-interface-test ]; then
        emit_src_core_tli "$SRC_CORE_TEST_TLI" --cfg test
        return "$?"
    fi
    _lint_chunk="$LINT_CHUNK_DIR/$_chunk_id.txt"
    _chunk_out="$LINT_CHUNK_DIR/$_chunk_id.stdout"
    _chunk_err="$LINT_CHUNK_DIR/$_chunk_id.stderr"
    _chunk_status_file="$LINT_CHUNK_DIR/$_chunk_id.status"
    set --
    _src_rules=0
    _test_cfg=0
    while IFS= read -r _lint_source; do
        [ -n "$_lint_source" ] || continue
        set -- "$@" "$_lint_source"
        case "$_lint_source" in
            src/*) _src_rules=1 ;;
        esac
        if gate_stdlib_needs_test_cfg "$_lint_source"; then
            _test_cfg=1
        fi
    done < "$_lint_chunk"
    if [ "$_src_rules" -eq 1 ] || [ -f "$_lint_chunk.compiler" ]; then
        set -- --stdlib-root "$ROOT/stdlib" --stdlib-root "$ROOT/src" "$@"
    else
        set -- --stdlib-root "$ROOT/stdlib" "$@"
    fi
    if [ "$_test_cfg" -eq 1 ]; then
        set -- --cfg test "$@"
    fi
    _chunk_status=0
    if [ -f "$_lint_chunk.windows" ]; then
        lint_chunk_pass windows "$_chunk_out" "$_chunk_err" "$@" || _chunk_status=$?
    else
        lint_chunk_pass host "$_chunk_out" "$_chunk_err" "$@" || _chunk_status=$?
    fi
    printf '%s\n' "$_chunk_status" > "$_chunk_status_file"
    # Always return 0 so every chunk runs and all findings across the corpus are collected.
    return 0
}

bounded_pool_init "$LINT_POOL_DIR" "$LINT_POOL_BUDGET_MIB" "$LINT_POOL_QUEUE" || exit 1
bounded_pool_start "$LINT_POOL_DIR" "$LINT_WORKERS"
bounded_pool_join "$LINT_POOL_DIR" || exit 1

lint_status=0
for lint_chunk in "$LINT_CHUNK_DIR"/lint.*.txt; do
    [ -f "$lint_chunk" ] || continue
    chunk_id=$(basename "$lint_chunk" .txt)
    [ ! -s "$LINT_CHUNK_DIR/$chunk_id.stdout" ] || cat "$LINT_CHUNK_DIR/$chunk_id.stdout" >> "$STDOUT"
    [ ! -s "$LINT_CHUNK_DIR/$chunk_id.stderr" ] || cat "$LINT_CHUNK_DIR/$chunk_id.stderr" >> "$STDERR"
    read -r chunk_status < "$LINT_CHUNK_DIR/$chunk_id.status"
    if [ "$chunk_status" -ne 0 ]; then
        [ "$lint_status" -ne 0 ] || lint_status=$chunk_status
    fi
done

if [ "$lint_status" -ne 0 ]; then
    if [ ! -s "$STDERR" ]; then
        : > "$ACTUAL"
        [ ! -s "$STDOUT" ] || awk '
            /^--- / { next }
            /^lint: [0-9][0-9]* finding\(s\)$/ { next }
            NF { print }
        ' "$STDOUT" | LC_ALL=C sort > "$ACTUAL"

        if [ -s "$ACTUAL" ]; then
            echo "TypeLisp lint found finding(s):" >&2
            cat "$ACTUAL" >&2
            echo "Fix or lint-allow findings." >&2
            exit 1
        fi
    fi

    echo "TypeLisp lint failed for the batched source set:" >&2
    if [ -s "$STDERR" ]; then
        echo "stderr:" >&2
        sed 's/^/  /' "$STDERR" >&2 || true
    fi
    if [ -s "$STDOUT" ]; then
        echo "stdout:" >&2
        sed 's/^/  /' "$STDOUT" >&2 || true
    fi
    exit 1
fi

echo "TypeLisp lint check passed for $count file(s); 0 finding(s)."
