#!/usr/bin/env sh
set -eu

mkdir -p "$FIXTURE_TMP/root"

# `m.n` is the module's `n` although the own global `m` has that field; `m.k`
# and a local `m` are fields.
printf '%s\n' '(define n : i64 3)' > "$FIXTURE_TMP/root/dep.tl"
cat > "$FIXTURE_TMP/root/main.tl" <<'EOF'
(import dep as m)
(defstruct Own (n i64) (k i64))
(define m : Own (Own 1 5))
(define (main) : i64 (+ m.n m.k))
(define (local [m : Own]) : i64 m.n)
EOF
