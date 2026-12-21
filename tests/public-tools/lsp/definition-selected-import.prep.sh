#!/usr/bin/env sh
set -eu

mkdir -p "$FIXTURE_TMP/root"
cat > "$FIXTURE_TMP/root/lib.tl" <<'EOF'
(defmacro (bar [v : i64]) : i64 `(+ ,v 1))
(define (plain [x : i64]) : i64 (+ x 1))
EOF
printf '%s\n' '(import lib.bar as m)' '(import lib.plain as p)' \
    '(define (main) : i64 (+ (m 41) (p 0)))' > "$FIXTURE_TMP/root/main.tl"
