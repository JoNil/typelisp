;; `limit` is never negative, so the two compares in `inside` become one unsigned
;; compare. The pass learns that from the global's stores, not from the function, and
;; has to tell the IR check: otherwise the check tries a negative `limit` and reports
;; correct code. `rd` reads the global with an explicit load.
(import stdlib.comptime)
(import stdlib.io)

(defmacro (rd [g : comptime.Expr]) : i64
  `(unsafe
    (ptr-read (ptr-addr-of ,g))))

(define limit : i64
  7)

(define (touch [a : i64]) : i64
  (begin
    (set! limit (rd limit))
    a))

(define (inside [a : i64] [b : i64]) : i64
  (let
    [s : i64 a]
    (when (and (>= a 0) (< a (rd limit))) (set! s (+ s 5)))
    (+ s (* b 7))))

(define (main) : i64
  (let
    [n : i64 (io.arg-count)]
    (+ (touch n) (+ (inside (+ n 4) (+ n 2)) (inside (- n 9) n)))))