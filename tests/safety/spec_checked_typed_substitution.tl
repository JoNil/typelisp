;; A substituted comptime value keeps its parameter's type: `n` is an i64 in
;; `outer`, so the nested argument shifts at 64 bits.
(define (g [comptime x : bool]) : i64
  (if x
    1
    42))

(define (outer [comptime n : i64]) : i64
  (g (< (shl n 31) 0)))

(define (main) : i64
  (outer (ann 1 : i64)))