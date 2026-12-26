;: #8505: macro-expanded foreach inside foreach is rejected.
(defmacro (inner-fill [out : Expr] [n : Expr]) : Expr
  `(foreach ([j : i64 0 ,n]) (set! (array-ref ,out j) j)))

(define (fill [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach ([i : i64 0 n]) (inner-fill out n)))

(define (main) : i64
  0)