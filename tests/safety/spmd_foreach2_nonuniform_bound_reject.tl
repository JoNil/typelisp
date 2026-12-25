;: Rank-2 bounds in a helper called from spmd-scan must be uniform.
(define (run-inner [n : i64]) : unit
  (foreach ([y : i64 0 n] [x : i64 0 3]) unit))

(define (main) : i64
  (let
    [xs : (Array i64 3) (make-array i64 3)]
    (spmd-scan
      sum
      ([i : i64 0 3] [prefix : i64 0])
      (array-ref xs i)
      (run-inner i))
    0))