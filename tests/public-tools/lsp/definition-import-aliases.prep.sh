#!/usr/bin/env sh
set -eu

mkdir -p "$FIXTURE_TMP/root/sibling" "$FIXTURE_TMP/root/samefile"

cat > "$FIXTURE_TMP/root/sibling/lib.tl" <<'EOF'
(define (bar [x : i64]) : i64 (+ x 1))
EOF
cat > "$FIXTURE_TMP/root/sibling/uses.tl" <<'EOF'
(import lib as unrelated)
(define (foo) : i64 (unrelated.bar 3))
EOF
printf '%s\n' '(import uses)' '(import lib.bar as plain)' \
    '(define (main) : i64 (plain 42))' > "$FIXTURE_TMP/root/sibling/main.tl"

cat > "$FIXTURE_TMP/root/samefile/lib.tl" <<'EOF'
(define (bar [x : i64]) : i64 (+ x 1))
EOF
printf '%s\n' '(import lib as other)' '(import lib.bar as plain)' \
    '(define (main) : i64 (plain 42))' > "$FIXTURE_TMP/root/samefile/main.tl"
