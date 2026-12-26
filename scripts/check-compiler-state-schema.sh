#!/usr/bin/env sh
set -eu

# check-compiler-state-schema.sh - packed compiler state stays behind its
# schema (#7021).
#
# The lowerer's state cells are declared once by
# `compiler-state-directory-schema` (src/compiler_state_schema.tl), whose
# generated typed accessors are the only code that addresses them. The generic
# macros they replaced took a slot and a pointee type as independent caller
# arguments, so any call could read a cell through the wrong pointer type.
# This check fails if one of those retired spellings appears again in a
# TypeLisp source.
#
# Usage: scripts/check-compiler-state-schema.sh

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

# The retired generic lower-state accessors, as whole symbols: a generated
# accessor such as `compiler-lower-state-cell-count` would not match.
RETIRED='(^|[^a-z0-9?!*_-])compiler-lower-state-(read|write!|cell)([^a-z0-9?!*_-]|$)'

# Print "file:line:text" for every retired spelling under the given roots.
find_retired() {
    find "$@" -name '*.tl' -type f -print | LC_ALL=C sort | awk -v retired="$RETIRED" '
        {
            file = $0
            line = 0
            while ((getline text < file) > 0) {
                line++
                if (text ~ retired) print file ":" line ":" text
            }
            close(file)
        }'
}

check_roots() {
    found=$(find_retired "$@")
    if [ -n "$found" ]; then
        echo "compiler-state-schema: retired generic state accessors found; use the schema's typed accessors (src/compiler_state_schema.tl):" >&2
        printf '%s\n' "$found" >&2
        return 1
    fi
    return 0
}

mkdir -p "$ROOT/target/exp"
WORKDIR=$(mktemp -d "$ROOT/target/exp/compiler-state-schema.XXXXXX")
case "$WORKDIR" in "$ROOT/target/exp/compiler-state-schema."??????) ;; *) exit 1 ;; esac
trap 'if [ "$?" -eq 0 ]; then rm -rf -- "${WORKDIR:?}"; fi' EXIT
FIXTURE_METRICS_TOOLS=$ROOT/scripts
. "$ROOT/scripts/lib-fixture-metrics.sh"
fixture_metrics_init "$WORKDIR"

if [ "$#" -ne 0 ]; then
    echo "usage: scripts/check-compiler-state-schema.sh" >&2
    exit 2
fi
fixture_metrics_run scan check_roots src stdlib tests
echo "[compiler-state-schema] no retired state accessor spellings"
