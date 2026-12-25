;: spmd-reduce index binding is read-only under &mut borrow.
(define (main) : i64
  (spmd-reduce
    sum
    ([i : i64 0 4])
    0
    (let
      [_ (&mut i)]
      i)))