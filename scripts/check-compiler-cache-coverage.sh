#!/usr/bin/env sh
set -eu

# check-compiler-cache-coverage.sh - fast coverage audit for compiler cache-miss
# benchmarks. Every scripts/ harness whose name advertises a benchmark,
# compile, scaling, measurement or linker pass must be classified in
# perf/compiler-cache-benchmarks.tsv. Each compile-benchmark row must source the
# shared cycle library and call bench_compiler_cache_. The unit-testable
# --scripts-dir/--registry options point the same checks at fixtures.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
SCRIPTS_DIR="$ROOT/scripts"
REGISTRY="$ROOT/perf/compiler-cache-benchmarks.tsv"

usage() {
    cat <<'EOF'
usage: scripts/check-compiler-cache-coverage.sh [--scripts-dir DIR] [--registry FILE]
EOF
}

while [ "$#" -gt 0 ]; do
    case "$1" in
        --scripts-dir)
            [ "$#" -ge 2 ] || { usage >&2; exit 2; }
            SCRIPTS_DIR=$2
            shift 2
            ;;
        --registry)
            [ "$#" -ge 2 ] || { usage >&2; exit 2; }
            REGISTRY=$2
            shift 2
            ;;
        -h | --help)
            usage
            exit 0
            ;;
        *)
            usage >&2
            exit 2
            ;;
    esac
done

[ -d "$SCRIPTS_DIR" ] || {
    echo "[compiler-cache-coverage] missing scripts directory: $SCRIPTS_DIR" >&2
    exit 1
}
[ -f "$REGISTRY" ] || {
    echo "[compiler-cache-coverage] missing registry: $REGISTRY" >&2
    exit 1
}

_matches=
for _path in "$SCRIPTS_DIR"/*; do
    [ -f "$_path" ] || continue
    _name=${_path##*/}
    case "$_name" in
        lib-*.sh | *-self-test.sh) continue ;;
    esac
    case "$_name" in
        *bench* | *compile* | *scale* | *scaling* | *measure* | *linker*) ;;
        *) continue ;;
    esac
    _matches="${_matches}${_matches:+
}$_name"
done

printf '%s\n' "$_matches" | LC_ALL=C awk -F '\t' -v registry="$REGISTRY" -v scripts_dir="$SCRIPTS_DIR" '
    function fail(message) {
        print "[compiler-cache-coverage] " message > "/dev/stderr"
        invalid = 1
    }
    BEGIN {
        expected = "script\tclass\tcache_miss_flag\tmodes\tnotes"
        while ((status = (getline line < registry)) > 0) {
            sub(/\r$/, "", line)
            if (line == "" || line ~ /^#/) continue
            if (!header) {
                if (line != expected) {
                    fail(registry ": expected " expected)
                    exit 1
                }
                header = 1
                continue
            }
            nf = split(line, field, "\t")
            if (nf != 5) {
                fail(registry ": expected 5 tab-separated fields at row " ++rows)
                continue
            }
            rows++
            if (field[1] in seen) {
                fail(registry ": duplicate script: " field[1])
                continue
            }
            seen[field[1]] = 1
            class[field[1]] = field[2]
            order[rows] = field[1]
        }
        if (status < 0) fail(registry ": cannot read registry")
        if (!header) fail(registry ": missing registry header")
        if (invalid) exit 1

        while ((status = (getline name)) > 0) {
            sub(/\r$/, "", name)
            if (name == "") continue
            checked++
            if (!(name in seen))
                fail("unregistered benchmark script: scripts/" name)
        }
        if (status < 0) fail("cannot read script inventory")
        if (checked == 0) fail("no benchmark scripts found in " scripts_dir)

        for (i = 1; i <= rows; i++) {
            name = order[i]
            if (class[name] != "compile-benchmark") continue
            path = scripts_dir "/" name
            sourced = 0
            called = 0
            while ((status = (getline line < path)) > 0) {
                if (line ~ /(^|[^A-Za-z0-9_])lib-benchmark-cycles[.]sh/) sourced = 1
                if (line ~ /bench_compiler_cache_[A-Za-z0-9_]*[[:space:](]/) called = 1
            }
            if (status < 0) fail("cannot read compile-benchmark script: scripts/" name)
            if (!sourced)
                fail("compile-benchmark row does not source lib-benchmark-cycles.sh: " name)
            if (!called)
                fail("compile-benchmark row does not call bench_compiler_cache_: " name)
        }
        if (invalid) exit 1
    }
'
