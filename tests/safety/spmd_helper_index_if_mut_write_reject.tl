;: Mutating a helper index parameter in one branch clears its contiguous destination-index role after the merge.
(define (bad-branch [flag : bool] [k : i64] [out : (&mut (Array i64 4))]) : unit
  (begin
    (if flag
      unit
      (set! k (+ k 1)))
    (set! (array-ref (deref out) k) 1)))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (bad-branch false i (&mut out)))
    0))