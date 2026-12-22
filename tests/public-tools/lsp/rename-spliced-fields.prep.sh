#!/usr/bin/env sh
set -eu

mkdir -p "$FIXTURE_TMP/root"
cat > "$FIXTURE_TMP/root/first.tl" <<'EOF'
(module first)
(defstruct A (num i64))
EOF

cat > "$FIXTURE_TMP/root/shapes.tl" <<'EOF'
(module shapes)
(defstruct A (num i64) (other i64))
(defstruct B (num i64) (other i64))
(define (read-a [v : A]) : i64 v.num)
(define (read-b [v : B]) : i64 v.num)
EOF
