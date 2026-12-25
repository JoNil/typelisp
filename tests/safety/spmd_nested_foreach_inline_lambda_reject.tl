;; #8505: an immediately-called lambda containing foreach inside foreach must be rejected.
(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (foreach
      ([i : i64 0 4])
      ((lambda ([a : (&mut (Slice i64))] [m : i64]) : unit
          (foreach ([j : i64 0 m]) (set! (array-ref a j) j)))
        (&mut out)
        4))
    0))