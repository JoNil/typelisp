#!/usr/bin/env sh
set -eu

printf '(import stdlib.string)\n(define (size [s : (& str)]) : i64 (string-length s))\n' > "$FIXTURE_TMP/other.tl"
