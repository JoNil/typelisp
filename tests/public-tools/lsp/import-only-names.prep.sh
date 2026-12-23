#!/usr/bin/env sh
set -eu

printf '%s\n' '(define (get) : i64 5)' > "$FIXTURE_TMP/dep.tl"
printf '%s\n' '(import dep.get)' '(define (own) : i64 (get))' > "$FIXTURE_TMP/relay.tl"
printf '%s\n' '(defmacro (family [T : type]) : Module' \
    '  `(begin (module counters) (define (start) : ,T 42) (defmacro (stop) : Expr `2)))' \
    > "$FIXTURE_TMP/family.tl"
printf '%s\n' '(import family)' '(import (family.family i64))' \
    '(define (own) : i64 (start))' > "$FIXTURE_TMP/user.tl"
