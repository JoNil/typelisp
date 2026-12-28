;: Mutating a helper index parameter inside an index offset expression downgrades it to Value.
(define (bad-offset [k : i64] [v : i64] [out : (&mut (Array i64 4))]) : unit
  (set!
    (array-ref
      (deref out)
      (+
        (begin
          (set! k 0)
          (cast 0 : i64))
        k))
    v))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (bad-offset i i (&mut out)))
    0))