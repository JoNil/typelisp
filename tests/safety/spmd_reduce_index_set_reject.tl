;: spmd-reduce index binding is read-only under set!.
(define (main) : i64
  (spmd-reduce
    sum
    ([i : i64 0 4])
    0
    (let
      [_ : unit (set! i 1)]
      i)))