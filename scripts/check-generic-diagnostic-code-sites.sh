#!/usr/bin/env sh
set -eu

# check-generic-diagnostic-code-sites.sh - public diagnostics do not gain new
# generic fallback codes (#6953).
#
# E0100 (unclassified parse error) and E0200 (unclassified typecheck error) are
# the registry's fallback codes: a user who sees one learns only the phase. A
# producer should give its diagnostic a specific code instead. This check lists
# every compiler source site that can construct one of the fallback codes and
# compares the list with scripts/generic-diagnostic-code-sites.tsv. A site is
# the definition that holds the construction, so moving code inside a
# definition does not change it. Every column-0 form starts a new site, and a
# construction outside any definition is a "(top level)" site.
#
# A construction is any of:
#   - the symbol `compiler-diagnostic-code-parse` or
#     `compiler-diagnostic-code-typecheck`, called or as a function value;
#   - the kind `UnclassifiedParse`, parenthesized or bare, or `Unclassified` in compiler_diagnostic or
#     a module that imports it (other modules have unrelated `Unclassified`
#     kinds);
#   - the literal code "E0100"/"E0200" or its kind tag `__tl_tc_kind:E0x00:`.
# Test modules (`*_tests.tl`, src/tests/) are not public producers.
#
# It fails when a site is missing from the allowlist, when an allowlist entry
# no longer matches a site, or when an entry's reason does not name its owning
# issue (`#N`). Allowlist rows are tab-separated: path, definition, code,
# reason.
#
# Usage: scripts/check-generic-diagnostic-code-sites.sh

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

ALLOWLIST=scripts/generic-diagnostic-code-sites.tsv

# Print "path<TAB>definition<TAB>code" once per site under the source root $1,
# with paths relative to $1's parent.
list_sites() (
    cd "$1/.."
    base=$(basename "$1")
    find "$base" -name '*.tl' -type f ! -name '*_tests.tl' ! -path "$base/tests/*" -print |
        LC_ALL=C sort |
        LC_ALL=C awk '
        function has_word(text, word,   rest, at, before, after) {
            rest = text
            while ((at = index(rest, word)) > 0) {
                before = at > 1 ? substr(rest, at - 1, 1) : ""
                after = substr(rest, at + length(word), 1)
                if (before !~ /[A-Za-z0-9?!*_<>=+-]/ && after !~ /[A-Za-z0-9?!*_<>=+-]/) return 1
                rest = substr(rest, at + length(word))
            }
            return 0
        }
        {
            file = $0
            def = "(top level)"
            imports = (file ~ /(^|\/)compiler_diagnostic\.tl$/)
            while ((getline text < file) > 0) {
                if (text ~ /^\(import compiler_diagnostic([ )]|$)/) imports = 1
                # A column-0 form starts a new site; the nearest definition
                # header at any indent names it, so a definition inside a
                # top-level `cfg` is its own site.
                if (text ~ /^\(/) def = "(top level)"
                if (match(text, /\((define[a-z-]*|defmacro|defenum|defstruct) \(?[^ ()]/)) {
                    name = substr(text, RSTART + 1)
                    sub(/^(define[a-z-]*|defmacro|defenum|defstruct) \(?/, "", name)
                    sub(/[ )].*$/, "", name)
                    def = name
                }
                # Whole symbols, parenthesized or bare (a function value too);
                # a module qualifier ends in a dot, which is a boundary.
                code = ""
                if (has_word(text, "compiler-diagnostic-code-parse") ||
                    has_word(text, "UnclassifiedParse") ||
                    text ~ /"E0100"/ || text ~ /__tl_tc_kind:E0100:/) code = "E0100"
                else if (has_word(text, "compiler-diagnostic-code-typecheck") ||
                    (imports && has_word(text, "Unclassified")) ||
                    text ~ /"E0200"/ || text ~ /__tl_tc_kind:E0200:/) code = "E0200"
                if (code == "" || text ~ /^[ \t]*;/) continue
                key = file "\t" def "\t" code
                if (!(key in seen)) {
                    seen[key] = 1
                    print key
                }
            }
            close(file)
        }'
)

# Compare the sites under source root $1 with allowlist $2.
check_root() {
    sites=$WORKDIR/sites.tsv
    allowed=$WORKDIR/allowed.tsv
    list_sites "$1" | LC_ALL=C sort -u >"$sites"
    status=0
    if LC_ALL=C awk -F '\t' 'NR > 1 && ($4 == "" || $4 !~ /#[0-9]+/) { print; bad = 1 } END { exit bad ? 0 : 1 }' "$2" >"$WORKDIR/unreasoned.tsv"; then
        echo "generic-diagnostic-code-sites: allowlist entries must give a reason naming the owning issue (#N):" >&2
        cat "$WORKDIR/unreasoned.tsv" >&2
        status=1
    fi
    LC_ALL=C awk -F '\t' 'NR > 1 { print $1 "\t" $2 "\t" $3 }' "$2" | LC_ALL=C sort -u >"$allowed"
    unlisted=$(LC_ALL=C comm -23 "$sites" "$allowed")
    if [ -n "$unlisted" ]; then
        echo "generic-diagnostic-code-sites: new public construction of a generic diagnostic code; give the diagnostic a specific registry code, or allowlist the site in $ALLOWLIST with a reason naming its issue:" >&2
        printf '%s\n' "$unlisted" >&2
        status=1
    fi
    stale=$(LC_ALL=C comm -13 "$sites" "$allowed")
    if [ -n "$stale" ]; then
        echo "generic-diagnostic-code-sites: allowlist entries match no site; remove them from $ALLOWLIST:" >&2
        printf '%s\n' "$stale" >&2
        status=1
    fi
    return "$status"
}

mkdir -p "$ROOT/target/exp"
WORKDIR=$(mktemp -d "$ROOT/target/exp/generic-diagnostic-code-sites.XXXXXX")
case "$WORKDIR" in "$ROOT/target/exp/generic-diagnostic-code-sites."??????) ;; *) exit 1 ;; esac
trap 'rm -rf -- "${WORKDIR:?}"' EXIT

if [ "$#" -ne 0 ]; then
    echo "usage: scripts/check-generic-diagnostic-code-sites.sh" >&2
    exit 2
fi
check_root src "$ALLOWLIST"
echo "[generic-diagnostic-code-sites] $(LC_ALL=C awk 'NR > 1' "$ALLOWLIST" | wc -l | tr -d ' ') allowlisted generic-code sites; no new ones"
