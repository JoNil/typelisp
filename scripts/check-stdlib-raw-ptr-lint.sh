#!/usr/bin/env sh
set -eu

# Stdlib safe-boundary lint.
#
# Two zero-count invariants over every git-tracked non-test stdlib source
# (`stdlib/**/*.tl` outside `stdlib/tests/`):
#
# 1. No safe function takes a raw pointer. A `(define (f ...) ...)` whose
#    parameter list mentions `Ptr` or `MutPtr` anywhere must be the single
#    declaration of an `(unsafe (define ...))` wrapper, the only form the parser
#    accepts as an unsafe function. This covers top-level definitions, those
#    nested under `(cfg ...)` (which must be `(cfg p (unsafe (define ...)))`)
#    and those a macro emits through a quasiquote template. A value-form
#    `(define f : (-> P... R) ...)` whose parameter types mention a raw pointer
#    is held to the same rule. A raw-pointer return type or an `(unsafe ...)`
#    body does not make a function unsafe to call and is not flagged.
# 2. No `define` or `defmacro` names a `*-shared-view` helper (#9257).
#
# The scanner is a paren-, string-, character-literal- and comment-aware
# POSIX awk reader (GNU awk, mawk and MSYS2 awk alike); no compiler is built
# or run.
#
# usage: scripts/check-stdlib-raw-ptr-lint.sh

usage() {
    cat >&2 <<'EOF'
usage: scripts/check-stdlib-raw-ptr-lint.sh

Fail when a git-tracked non-test stdlib/**/*.tl file defines a safe function
with a Ptr/MutPtr parameter or a *-shared-view define/defmacro.
EOF
}

while [ "$#" -gt 0 ]; do
    case "$1" in
        -h | --help)
            usage
            exit 0
            ;;
        *)
            usage
            exit 2
            ;;
    esac
done

FIXTURE_METRICS_TOOLS=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
ROOT=${STDLIB_RAW_PTR_LINT_ROOT:-$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)}

# The tracked non-test stdlib sources, one repository-relative path per line.
source_files() {
    git -C "$1" ls-files -- 'stdlib/*.tl' |
        LC_ALL=C awk '!/^stdlib\/tests\//' |
        LC_ALL=C sort
}

# Read the manifest of paths on stdin (relative to $1) and print one
# `path:line: message` row per violation. Every frame records its head atom,
# its element count and the line of its open paren; a list that is the second
# element of a `define`/`defmacro` frame is its signature, and a `Ptr`/`MutPtr`
# atom inside a signature after the name marks the definition. A marked
# `define` is sealed only when its enclosing frame is headed `unsafe`.
# getline/close preserves individual lines even without a final LF, and a
# string or `;` comment never yields a token.
scan() {
    LC_ALL=C awk -v root="$1" '
        function open_frame(bracket,    template) {
            template = prefixed
            element()
            depth++
            head[depth] = ""
            count[depth] = 0
            opened[depth] = lineno
            pointer[depth] = 0
            name[depth] = ""
            signature[depth] = 0
            quoted[depth] = template
            spliced[depth] = 0
            colon[depth] = 0
            arrow[depth] = 0
            first_pointer[depth] = 0
            if (!bracket && depth > 1 && count[depth - 1] == 2 &&
                (head[depth - 1] == "define" || head[depth - 1] == "defmacro")) {
                signature[depth] = 1
            }
            # The annotated type of a value-form `(define name : T ...)`.
            if (!bracket && depth > 1 && count[depth - 1] == 4 &&
                head[depth - 1] == "define" && colon[depth - 1]) {
                arrow[depth] = 1
            }
            insig[depth] = signature[depth] ? depth : insig[depth - 1]
            intype[depth] = arrow[depth] ? depth : intype[depth - 1]
        }
        function close_frame() {
            if (depth == 0) return
            # A function type `(-> P... R)` takes a raw pointer when one of
            # its parameter elements (every element but the head and the
            # last) mentions Ptr/MutPtr.
            if (arrow[depth] && head[depth] == "->" && first_pointer[depth] &&
                first_pointer[depth] < count[depth]) {
                pointer[depth - 1] = 1
            }
            # Only an unquoted, unspliced `(unsafe (define ...))` seals.
            if (head[depth] == "define" && pointer[depth] &&
                !(depth > 1 && head[depth - 1] == "unsafe" && !spliced[depth - 1] &&
                  count[depth - 1] == 2 && !quoted[depth])) {
                print path ":" opened[depth] ": safe function `" name[depth] \
                    "` takes a raw-pointer (Ptr/MutPtr) parameter; seal it as (unsafe (define ...)) or borrow with &/&mut"
            }
            if ((head[depth] == "define" || head[depth] == "defmacro") && name[depth] ~ /-shared-view/) {
                print path ":" opened[depth] ": `" head[depth] " " name[depth] \
                    "` defines a *-shared-view helper; borrow with (& x)/(&mut x) instead (#9257)"
            }
            depth--
        }
        # Count one element of the innermost frame; a definition frame takes
        # the name of its second element (a value name or its signature head).
        function element() {
            prefixed = 0
            if (depth == 0) return
            count[depth]++
        }
        function atom(text,    template) {
            template = prefixed
            prefixed = 0
            if (depth == 0) return
            element()
            if (count[depth] == 1) {
                head[depth] = text
                spliced[depth] = template
                if (signature[depth]) name[depth - 1] = text
            } else if (count[depth] == 2 &&
                (head[depth] == "define" || head[depth] == "defmacro")) {
                name[depth] = text
            } else if (count[depth] == 3 && head[depth] == "define" && text == ":") {
                colon[depth] = 1
            }
            if (text == "Ptr" || text == "MutPtr") {
                if (insig[depth] && !(depth == insig[depth] && count[depth] == 1)) {
                    pointer[insig[depth] - 1] = 1
                }
                if (intype[depth] && !first_pointer[intype[depth]]) {
                    first_pointer[intype[depth]] = count[intype[depth]]
                }
            }
        }
        function scan_line(text) {
            rest = text
            while (rest != "") {
                if (instring) {
                    if (match(rest, /^([^"\\]|\\.)*"/)) {
                        rest = substr(rest, RLENGTH + 1)
                        instring = 0
                        continue
                    }
                    return
                }
                if (match(rest, /^[ \t\r]+/)) {
                    rest = substr(rest, RLENGTH + 1)
                    continue
                }
                c = substr(rest, 1, 1)
                if (c == ";") return
                if (c == "\"") {
                    element()
                    instring = 1
                    rest = substr(rest, 2)
                    continue
                }
                if (c == "(" || c == "[") {
                    open_frame(c == "[")
                    rest = substr(rest, 2)
                    continue
                }
                if (c == ")" || c == "]") {
                    close_frame()
                    rest = substr(rest, 2)
                    continue
                }
                if (c == "\047") {
                    # A character literal is one element; any other apostrophe
                    # is a quote prefix.
                    if (substr(rest, 2, 1) == "\\" && substr(rest, 4, 1) == "\047") {
                        element()
                        rest = substr(rest, 5)
                    } else if (length(rest) >= 3 && substr(rest, 2, 1) != "\047" &&
                        substr(rest, 3, 1) == "\047") {
                        element()
                        rest = substr(rest, 4)
                    } else {
                        rest = substr(rest, 2)
                        prefixed = 1
                    }
                    continue
                }
                if (c == "`" || c == ",") {
                    rest = substr(rest, 2)
                    if (c == "," && substr(rest, 1, 1) == "@") rest = substr(rest, 2)
                    prefixed = 1
                    continue
                }
                # A symbol or number run: the symbol bytes of src/lex.tl.
                if (match(rest, /^[A-Za-z0-9*+.\/:<=>?!%&_-]+/)) {
                    atom(substr(rest, 1, RLENGTH))
                    rest = substr(rest, RLENGTH + 1)
                    continue
                }
                rest = substr(rest, 2)
            }
        }
        {
            path = $0
            file = root "/" path
            depth = 0
            instring = 0
            prefixed = 0
            lineno = 0
            insig[0] = 0
            intype[0] = 0
            while ((getline line < file) > 0) {
                lineno++
                scan_line(line)
            }
            close(file)
        }'
}

run_check() {
    _rc_manifest=$METRICS_WORK/manifest
    _rc_report=$METRICS_WORK/violations
    source_files "$ROOT" > "$_rc_manifest"
    _rc_files=$(LC_ALL=C awk 'END { print NR }' "$_rc_manifest")
    if [ "$_rc_files" -eq 0 ]; then
        echo "check-stdlib-raw-ptr-lint: no tracked stdlib/**/*.tl sources under $ROOT" >&2
        exit 1
    fi
    scan "$ROOT" < "$_rc_manifest" > "$_rc_report"
    _rc_violations=$(LC_ALL=C awk 'END { print NR }' "$_rc_report")
    if [ "$_rc_violations" -ne 0 ]; then
        cat "$_rc_report" >&2
        echo "check-stdlib-raw-ptr-lint: $_rc_violations violation(s) in $_rc_files stdlib sources" >&2
        exit 1
    fi
    echo "check-stdlib-raw-ptr-lint: 0 violations in $_rc_files stdlib sources"
}

mkdir -p "$ROOT/target/exp"
METRICS_WORK=$(mktemp -d "$ROOT/target/exp/stdlib-raw-ptr-lint.XXXXXX")
case "$METRICS_WORK" in "$ROOT/target/exp/stdlib-raw-ptr-lint."??????) ;; *) exit 1 ;; esac
cleanup() {
    _status=$?
    trap - EXIT
    rm -rf -- "${METRICS_WORK:?}"
    exit "$_status"
}
trap cleanup EXIT
trap 'exit 129' HUP
trap 'exit 130' INT
trap 'exit 143' TERM
. "$FIXTURE_METRICS_TOOLS/lib-fixture-metrics.sh"
fixture_metrics_init "$METRICS_WORK"
fixture_metrics_run scan run_check
