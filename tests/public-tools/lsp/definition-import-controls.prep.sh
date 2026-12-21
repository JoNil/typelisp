#!/usr/bin/env sh
set -eu

mkdir -p "$FIXTURE_TMP/root/dotted/lib" "$FIXTURE_TMP/root/dotted-selected/lib"
mkdir -p "$FIXTURE_TMP/root/quoted" "$FIXTURE_TMP/root/partial" \
    "$FIXTURE_TMP/root/malformed" "$FIXTURE_TMP/root/partial-module"
mkdir -p "$FIXTURE_TMP/root/dirnav/lib/bar.tl"

cat > "$FIXTURE_TMP/root/dotted/lib/bar.tl" <<'EOF'
(module lib.bar)
(defmacro (bar [v : i64]) : i64 `(+ ,v 1))
EOF
printf '%s\n' '(import lib.bar as m)' \
    '(define (main) : i64 (m.bar 41))' > "$FIXTURE_TMP/root/dotted/main.tl"

cat > "$FIXTURE_TMP/root/dotted-selected/lib/bar.tl" <<'EOF'
(module lib.bar)
(defmacro (baz [v : i64]) : i64 `(+ ,v 1))
EOF
printf '%s\n' '(import lib.bar.baz as plain)' \
    '(define (main) : i64 (plain 41))' > "$FIXTURE_TMP/root/dotted-selected/main.tl"

printf '%s\n' '(define (plain [x : i64]) : i64 x)' > "$FIXTURE_TMP/root/quoted/lib.tl"
printf '%s\n' '(import "lib.tl" as lib)' \
    '(define (main) : i64 (lib.plain 41))' > "$FIXTURE_TMP/root/quoted/main.tl"

printf '%s\n' '(define item : i64 41)' > "$FIXTURE_TMP/root/partial/lib.tl"
printf '%s\n' '(import lib.missing as x)' \
    '(define (main) : i64 0)' > "$FIXTURE_TMP/root/partial/main.tl"

printf '%s\n' '(import lib.)' '(define (main) : i64 0)' \
    > "$FIXTURE_TMP/root/malformed/main.tl"

printf '%s\n' '(define item : i64 41)' > "$FIXTURE_TMP/root/partial-module/lib.tl"
printf '%s\n' '(import lib' > "$FIXTURE_TMP/root/partial-module/main.tl"
printf '%s\n' '(import lib.bar as p)' \
    '(define (main) : i64 0)' > "$FIXTURE_TMP/root/dirnav/main.tl"
