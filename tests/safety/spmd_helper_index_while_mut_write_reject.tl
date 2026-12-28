;: Mutating a helper index parameter on a while back-edge downgrades it to Value before any array write.
(define (bad-while [k : i64] [out : (&mut (Array i64 4))]) : unit
  (let
    [n : i64 0]
    (while (< n 2)
      (set! (array-ref (deref out) k) n)
      (set! k 0)
      (set! n (+ n 1)))))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (bad-while i (&mut out)))
    0))