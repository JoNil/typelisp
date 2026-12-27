#!/usr/bin/env sh
# Exact expectation locations: @loc{repository-relative-path;column;source-line}.
# The source line must match exactly once (CRLF is accepted). Only the line
# number is derived; the column remains an independent, exact expectation.
# Read source inputs, never compiler output, to determine the expected span.
# With a third argument `variants`, an anchored spec prints three lines from
# one process: the resolved spec, then the same spec with every anchor's line
# and then every anchor's column moved by one (the planted location mutants).
resolve_source_locations() {
    case "$1" in
        *'@loc{'*) ;;
        *) printf '%s' "$1"; return ;;
    esac
    SOURCE_LOCATION_SPEC=$1 SOURCE_LOCATION_ROOT=${2:-$ROOT} SOURCE_LOCATION_VARIANTS=${3:-} awk '
        function fail(message) {
            print "source location expectation: " message > "/dev/stderr"
            exit 1
        }
        BEGIN {
            rest = ENVIRON["SOURCE_LOCATION_SPEC"]
            root = ENVIRON["SOURCE_LOCATION_ROOT"]
            result = line_result = column_result = ""
            while (start = index(rest, "@loc{")) {
                text = substr(rest, 1, start - 1)
                result = result text
                line_result = line_result text
                column_result = column_result text
                rest = substr(rest, start + 5)
                end = index(rest, "}")
                if (!end) fail("unterminated anchor")
                spec = substr(rest, 1, end - 1)
                rest = substr(rest, end + 1)
                sep = index(spec, ";")
                path = substr(spec, 1, sep - 1)
                spec = substr(spec, sep + 1)
                sep = index(spec, ";")
                column = substr(spec, 1, sep - 1)
                anchor = substr(spec, sep + 1)
                if (path !~ /^[A-Za-z0-9_][A-Za-z0-9_.\/-]*\.tl$/ || path ~ /\.\./ ||
                    column !~ /^[1-9][0-9]*$/ || anchor == "")
                    fail("invalid path, column or source line")
                matches = line_number = 0
                input = root "/" path
                while ((status = (getline line < input)) > 0) {
                    line_number++
                    sub(/\r$/, "", line)
                    if (line == anchor) {
                        matches++
                        found = line_number
                    }
                }
                close(input)
                if (status < 0) fail("cannot read " path)
                if (matches != 1) fail(path ": expected one anchor, found " matches)
                if (column + 0 > length(anchor)) fail(path ": column outside source line")
                result = result path ":" found ":" column
                line_result = line_result path ":" (found + 1) ":" column
                column_result = column_result path ":" found ":" (column + 1)
            }
            printf "%s", result rest
            if (ENVIRON["SOURCE_LOCATION_VARIANTS"] == "variants")
                printf "\n%s\n%s", line_result rest, column_result rest
        }
    ' < /dev/null
}

