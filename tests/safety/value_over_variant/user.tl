(import owned as Op)

(defenum Op
  (A i64)
  (B)
  (C))

(define (take) : i64
  (+ (Op.open Op.B) (Op.open Op.B)))