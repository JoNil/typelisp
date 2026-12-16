(import owned as Op)

(defenum Op
  (A i64)
  (B)
  (C))

(define (one) : unit
  (let
    [token Op.C]
    (Op.cleanup-token token)))

(define (main) : i64
  (one)
  (one)
  Op.total)