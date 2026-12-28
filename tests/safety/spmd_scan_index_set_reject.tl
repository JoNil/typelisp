;: spmd-scan index binding is read-only under set!.
(define (main) : i64
  (begin
    (spmd-scan sum ([i : i64 0 4] [acc : i64 0]) i (set! i 1))
    0))