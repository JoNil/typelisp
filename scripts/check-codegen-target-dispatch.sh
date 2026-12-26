#!/usr/bin/env sh
# Codegen target-dispatch boundary guard (#5347).
#
# One shared x86-64 backend serves Linux and Windows. Target choices live in
# named places only:
#   lower   - target-aware lowerer ABI shapes (`compiler_lower*.tl`);
#   abi-table - the ABI tables (`compiler_abi*.tl`), the only module role that
#             may branch on the ABI enum (`CompilerRegTargetAbi`) itself;
#   leaf    - platform leaf modules (`*_linux.tl`, `*_windows.tl`);
#   policy  - shared-core scopes that construct the target policy or its facts;
#   adapter - shared-core scopes that select a platform leaf or adapter;
#   test    - tests.
# Every other scope of the shared core stays target-neutral: it reads policy,
# ABI, object-format and runtime facts instead of testing Linux or Windows.
#
# Covered modules are discovered by rule, so a new module in the family is
# scanned without being listed: every `src/compiler_<family>*.tl` for the
# families below. A module's role follows from its name: `*_tests.tl` is test,
# `*_linux.tl` / `*_windows.tl` is leaf, `compiler_lower*` is lower,
# `compiler_abi*` is abi, anything else is shared core.
#
# Target tokens are matched textually, outside `;;` comment lines:
#   - backend target: `CompilerBackendTarget.{Linux,Windows}`, `BackendTarget*`,
#     `compiler-backend-target-{linux,windows}?`;
#   - lower mode: `CompilerLowerMode.*`, `CompilerLower{Linux,Windows}*`,
#     `lower-mode-{linux,windows}-*`;
#   - ABI enum: `CompilerRegTargetAbi.{Linux,Windows}`,
#     `compiler-abi-{linux,windows}?`, and the bare variants `(Linux)` and
#     `(Windows)` (exact parens, so `(LinuxAvx2)` is not one). A bare variant is
#     how a match arm or constructor of either enum is spelled; in a covered
#     module it is a target test whichever enum it belongs to;
#   - names: `target-{linux,windows}`, `{linux,windows}-x86_64`, and any
#     private ABI predicate spelled `*-{linux,windows}-abi?` (branch through the
#     compiler_abi facts instead);
#   - `defenum` arms of CompilerBackendTarget, CompilerLowerMode and
#     CompilerRegTargetAbi (reported under their qualified name, not as bare).
# Not covered: comments, other spellings of a target test (for example a
# variable bound to a variant and compared later, or a predicate whose name
# is outside the families above), and modules outside the covered family.
#
# Every target token found must match exactly one row of
# the per-module inventory directory (`scripts/codegen-target-dispatch.d/<module>.tsv`),
# with that row's count and a boundary its module's role admits. Production
# modules require exact positive integer counts; `role == test` (`*_tests.tl`)
# modules may use `*` (meaning >=1 observed match) as well as exact counts.
# A test module may cover itself with one `*`-scope row; every other row names
# its scope. `abi-table` rows (abi modules only) may classify ABI-enum tokens
# only. The optimizer may have no row at all: it reads target-independent
# compiler_abi cost facts, which keeps its output target-identical for IR parity.
#
# Usage: scripts/check-codegen-target-dispatch.sh
set -eu

if [ "$#" -ne 0 ]; then
    echo "usage: scripts/check-codegen-target-dispatch.sh" >&2
    exit 2
fi

ROOT=${CODEGEN_TARGET_DISPATCH_ROOT:-$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)}
cd "$ROOT"
INVENTORY=${CODEGEN_TARGET_DISPATCH_INVENTORY:-scripts/codegen-target-dispatch.d}
WORKDIR=${CODEGEN_TARGET_DISPATCH_DIR:-target/codegen-target-dispatch}

FAMILY_RE='^src/compiler_(lower|backend|regalloc|optimize|liveness|parallel_move|abi|x64|target_cfg)[a-z0-9_]*[.]tl$'

BARE_RE='[(](Linux|Windows)[)]'

ABI_TOKEN_RE='^(CompilerRegTargetAbi[.](Linux|Windows)|compiler-abi-(linux|windows)[?]|[(](Linux|Windows)[)])$'

TOKEN_RE='CompilerLowerMode[.](Linux|Windows)[[:alnum:]_]*|CompilerLower(Linux|Windows)[[:alnum:]_]*|lower-mode-(linux|windows)-[[:alnum:]_?-]+|CompilerBackendTarget[.](Linux|Windows)|BackendTarget(Linux|Windows)|compiler-backend-target-(linux|windows)[?]|CompilerRegTargetAbi[.](Linux|Windows)|compiler-abi-(linux|windows)[?]|[[:alnum:]_-]+-(linux|windows)-abi[?]|target-(linux|windows)|(linux|windows)-x86_64'

# Print `path<TAB>role` for every covered module.
discover_modules() {
    {
        for path in src/compiler_*.tl; do
            if [ -f "$path" ]; then
                printf '%s\n' "$path"
            fi
        done
    } | awk -v family="$FAMILY_RE" '
        $0 ~ family {
            if (/_tests[.]tl$/) role = "test"
            else if (/_(linux|windows)[.]tl$/) role = "leaf"
            else if (/^src\/compiler_lower/) role = "lower"
            else if (/^src\/compiler_abi/) role = "abi"
            else role = "core"
            printf "%s\t%s\n", $0, role
        }
    '
}

# Validate inventory directory and print `DIR/*.tsv` in LC_ALL=C sorted order.
list_inventory_files() {
    _dir=$1
    case "$_dir" in
        /) ;;
        */) _dir=${_dir%/} ;;
    esac
    if [ ! -d "$_dir" ]; then
        echo "missing codegen target dispatch inventory directory: $_dir" >&2
        return 1
    fi
    _entries=$(find "$_dir" -print | LC_ALL=C sort) || return 1
    _count=0
    while IFS= read -r _entry; do
        [ -n "$_entry" ] || continue
        [ "$_entry" != "$_dir" ] || continue
        _rel=${_entry#"$_dir"/}
        case "$_rel" in
            */*)
                echo "target dispatch inventory directory $_dir contains nested entry: $_rel" >&2
                return 1
                ;;
            .tsv)
                echo "target dispatch inventory directory $_dir contains invalid filename: $_rel" >&2
                return 1
                ;;
            *.tsv) ;;
            *)
                echo "target dispatch inventory directory $_dir contains unexpected non-.tsv entry: $_rel" >&2
                return 1
                ;;
        esac
        if [ ! -f "$_entry" ] || [ -L "$_entry" ]; then
            echo "target dispatch inventory directory $_dir contains non-regular entry: $_rel" >&2
            return 1
        fi
        _count=$((_count + 1))
    done <<EOF
$_entries
EOF
    if [ "$_count" -eq 0 ]; then
        echo "target dispatch inventory directory is empty (no *.tsv files): $_dir" >&2
        return 1
    fi
    while IFS= read -r _entry; do
        [ -n "$_entry" ] || continue
        [ "$_entry" != "$_dir" ] || continue
        printf '%s\n' "$_entry"
    done <<EOF
$_entries
EOF
}

# Print `file<TAB>scope<TAB>token<TAB>line` for every target token.
scan_tokens() {
    awk -v token_re="$TOKEN_RE" -v bare_re="$BARE_RE" '
function scope_name(text) {
    sub(/[[:space:]].*/, "", text)
    sub(/\).*/, "", text)
    sub(/\[.*/, "", text)
    return text
}
FNR == 1 {
    scope = "<toplevel>"
}
{
    line = $0
    if (line ~ /^\(define[[:space:]]+\(/) {
        text = line
        sub(/^\(define[[:space:]]+\(/, "", text)
        scope = scope_name(text)
    } else if (line ~ /^\(define[[:space:]]+/) {
        text = line
        sub(/^\(define[[:space:]]+/, "", text)
        scope = scope_name(text)
    } else if (line ~ /^\(defenum[[:space:]]+/) {
        text = line
        sub(/^\(defenum[[:space:]]+/, "", text)
        scope = "enum:" scope_name(text)
    } else if (line ~ /^\(defstruct[[:space:]]+/) {
        text = line
        sub(/^\(defstruct[[:space:]]+/, "", text)
        scope = "type:" scope_name(text)
    } else if (line ~ /^\(deftype[[:space:]]+/) {
        text = line
        sub(/^\(deftype[[:space:]]+/, "", text)
        scope = "type:" scope_name(text)
    }

    if (line ~ /^[[:space:]]*;;/) {
        next
    }

    if (scope == "enum:CompilerBackendTarget") {
        if (line ~ /^[[:space:]]*\(Linux\)/) {
            printf "%s\t%s\tCompilerBackendTarget.Linux\t%d\n", FILENAME, scope, FNR
        } else if (line ~ /^[[:space:]]*\(Windows\)/) {
            printf "%s\t%s\tCompilerBackendTarget.Windows\t%d\n", FILENAME, scope, FNR
        }
    }

    if (scope == "enum:CompilerRegTargetAbi") {
        if (line ~ /^[[:space:]]*\(Linux\)/) {
            printf "%s\t%s\tCompilerRegTargetAbi.Linux\t%d\n", FILENAME, scope, FNR
        } else if (line ~ /^[[:space:]]*\(Windows\)/) {
            printf "%s\t%s\tCompilerRegTargetAbi.Windows\t%d\n", FILENAME, scope, FNR
        }
    }

    if (scope == "enum:CompilerLowerMode") {
        if (line ~ /^[[:space:]]*\((Linux|Windows)(Scalar|Sse2|Avx2|Avx512)\)/) {
            token = line
            sub(/^[[:space:]]*\(/, "", token)
            sub(/\).*/, "", token)
            printf "%s\t%s\tCompilerLowerMode.%s\t%d\n", FILENAME, scope, token, FNR
        }
    }

    rest = line
    while (match(rest, token_re)) {
        token = substr(rest, RSTART, RLENGTH)
        printf "%s\t%s\t%s\t%d\n", FILENAME, scope, token, FNR
        rest = substr(rest, RSTART + RLENGTH)
    }

    if (scope !~ /^enum:/) {
        rest = line
        while (match(rest, bare_re)) {
            token = substr(rest, RSTART, RLENGTH)
            printf "%s\t%s\t%s\t%d\n", FILENAME, scope, token, FNR
            rest = substr(rest, RSTART + RLENGTH)
        }
    }
}
' "$@"
}

run_check() {
    mkdir -p "$WORKDIR"
    inv_files="$WORKDIR/inventory-files.txt"
    list_inventory_files "$INVENTORY" > "$inv_files" || return 1
    modules="$WORKDIR/modules.tsv"
    observed="$WORKDIR/observed.tsv"
    discover_modules > "$modules"
    if [ ! -s "$modules" ]; then
        echo "codegen target dispatch: no covered modules found" >&2
        return 1
    fi
    # shellcheck disable=SC2046
    scan_tokens $(cut -f1 "$modules") | sort > "$observed"

    awk -F '\t' -v inv_list="$inv_files" -v modules="$modules" -v observed="$observed" -v abi_token_re="$ABI_TOKEN_RE" '
BEGIN {
    valid_category["abi"] = 1
    valid_category["backend-mode"] = 1
    valid_category["entry"] = 1
    valid_category["object-format"] = 1
    valid_category["runtime"] = 1
    valid_category["target-cfg"] = 1
    valid_category["test-only"] = 1
    admits["core", "policy"] = 1
    admits["core", "adapter"] = 1
    admits["core", "test"] = 1
    admits["leaf", "leaf"] = 1
    admits["lower", "lower"] = 1
    admits["abi", "abi-table"] = 1
    admits["test", "test"] = 1
}
FILENAME == modules {
    role[$1] = $2
    next
}
FILENAME == inv_list {
    inv_path = $0
    sub(/\r$/, "", inv_path)
    if (inv_path == "") {
        next
    }
    mod_name = inv_path
    sub(/^.*\//, "", mod_name)
    sub(/\.tsv$/, "", mod_name)
    expected_src = "src/" mod_name ".tl"
    lno = 0
    file_rows = 0
    while ((st = (getline raw < inv_path)) > 0) {
        lno += 1
        sub(/\r$/, "", raw)
        if (raw == "" || raw ~ /^#/) {
            continue
        }
        file_rows += 1
        nf = split(raw, f, "\t")
        if (nf != 7) {
            printf "malformed target dispatch inventory %s:%d: expected 7 tab-separated fields\n", inv_path, lno > "/dev/stderr"
            failed = 1
            continue
        }
        if (f[1] != expected_src) {
            printf "target dispatch inventory %s:%d names `%s`, expected `%s` for module file\n", inv_path, lno, f[1], expected_src > "/dev/stderr"
            failed = 1
        }
        if (!(f[1] in role)) {
            printf "target dispatch inventory %s:%d names `%s`, which is not a covered module\n", inv_path, lno, f[1] > "/dev/stderr"
            failed = 1
        }
        if (!((f[3] == "policy") || (f[3] == "adapter") || (f[3] == "lower") || (f[3] == "leaf") || (f[3] == "abi-table") || (f[3] == "test"))) {
            printf "target dispatch inventory %s:%d: unknown boundary `%s`\n", inv_path, lno, f[3] > "/dev/stderr"
            failed = 1
        } else if ((f[1] in role) && !((role[f[1]], f[3]) in admits)) {
            printf "target dispatch inventory %s:%d: boundary `%s` is not allowed in %s module %s\n", inv_path, lno, f[3], role[f[1]], f[1] > "/dev/stderr"
            failed = 1
        }
        if (!(f[4] in valid_category)) {
            printf "target dispatch inventory %s:%d: unknown category `%s`\n", inv_path, lno, f[4] > "/dev/stderr"
            failed = 1
        }
        if ((f[3] == "test") != (f[4] == "test-only")) {
            printf "target dispatch inventory %s:%d: boundary test and category test-only go together\n", inv_path, lno > "/dev/stderr"
            failed = 1
        }
        if (f[1] ~ /^src\/compiler_optimize/) {
            printf "target dispatch inventory %s:%d: the optimizer must stay target-free\n", inv_path, lno > "/dev/stderr"
            failed = 1
        }
        if (f[6] == "*") {
            if (!(f[1] in role) || role[f[1]] != "test" || f[3] != "test") {
                printf "target dispatch inventory %s:%d: wildcard count `*` is only allowed for test modules (*_tests.tl)\n", inv_path, lno > "/dev/stderr"
                failed = 1
            }
        } else if (f[6] !~ /^[1-9][0-9]*$/) {
            printf "target dispatch inventory %s:%d: count must be a positive integer\n", inv_path, lno > "/dev/stderr"
            failed = 1
        }
        if ((f[2] == "*") && (f[3] != "test")) {
            printf "target dispatch inventory %s:%d: only a test row may cover a whole module (scope *)\n", inv_path, lno > "/dev/stderr"
            failed = 1
        }
        if (f[7] ~ /^[[:space:]]*$/) {
            printf "target dispatch inventory %s:%d: rationale is empty\n", inv_path, lno > "/dev/stderr"
            failed = 1
        }
        key = f[1] SUBSEP f[2] SUBSEP f[5]
        if (key in seen_row) {
            printf "duplicate target dispatch inventory %s:%d for %s\t%s\t%s\n", inv_path, lno, f[1], f[2], f[5] > "/dev/stderr"
            failed = 1
        }
        seen_row[key] = 1
        rows += 1
        row_file[rows] = f[1]
        row_scope[rows] = f[2]
        row_boundary[rows] = f[3]
        row_regex[rows] = f[5]
        row_expected[rows] = (f[6] == "*" ? "*" : (f[6] + 0))
    }
    if (st < 0) {
        printf "failed to read target dispatch inventory file: %s\n", inv_path > "/dev/stderr"
        failed = 1
    }
    close(inv_path)
    if (file_rows == 0) {
        printf "target dispatch inventory file is empty: %s\n", inv_path > "/dev/stderr"
        failed = 1
    }
    next
}
FILENAME == observed {
    total += 1
    matched = 0
    matched_row = 0
    for (idx = 1; idx <= rows; idx += 1) {
        if ($1 == row_file[idx] && (row_scope[idx] == "*" || $2 == row_scope[idx]) && $3 ~ ("^(" row_regex[idx] ")$")) {
            matched += 1
            matched_row = idx
        }
    }
    if (matched == 1) {
        actual[matched_row] += 1
        if (row_boundary[matched_row] == "abi-table" && $3 !~ abi_token_re) {
            printf "abi-table row admits ABI-enum tokens only: %s:%s scope=%s token=%s\n", $1, $4, $2, $3 > "/dev/stderr"
            failed = 1
        }
    } else if (matched == 0) {
        printf "unclassified target dispatch in %s module: %s:%s scope=%s token=%s\n", role[$1], $1, $4, $2, $3 > "/dev/stderr"
        failed = 1
    } else {
        printf "ambiguous target dispatch: %s:%s scope=%s token=%s matched %d rows\n", $1, $4, $2, $3, matched > "/dev/stderr"
        failed = 1
    }
    next
}
END {
    if (rows == 0) {
        print "target dispatch inventory is empty" > "/dev/stderr"
        failed = 1
    }
    for (idx = 1; idx <= rows; idx += 1) {
        count = actual[idx] + 0
        if (row_expected[idx] == "*") {
            if (count < 1) {
                printf "target dispatch count mismatch: %s scope=%s regex=%s expected=>=1 observed=%d\n", row_file[idx], row_scope[idx], row_regex[idx], count > "/dev/stderr"
                failed = 1
            }
        } else if (count != row_expected[idx]) {
            printf "target dispatch count mismatch: %s scope=%s regex=%s expected=%d observed=%d\n", row_file[idx], row_scope[idx], row_regex[idx], row_expected[idx], count > "/dev/stderr"
            failed = 1
        }
        per_boundary[row_boundary[idx]] += count
    }
    if (failed) {
        print "codegen target dispatch check failed" > "/dev/stderr"
        exit 1
    }
    printf "codegen target dispatch inventory covers %d occurrences across %d rows (policy %d, adapter %d, lower %d, leaf %d, abi-table %d, test %d)\n", total, rows, per_boundary["policy"], per_boundary["adapter"], per_boundary["lower"], per_boundary["leaf"], per_boundary["abi-table"], per_boundary["test"]
}
' "$modules" "$inv_files" "$observed"
}

run_check
