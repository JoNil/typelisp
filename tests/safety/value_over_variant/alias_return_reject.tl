(import owned as Op)

(defenum Op
  (A i64)
  (B)
  (C))

(define (take) : Op.Boxed
  Op.B)

(define (main) : i64
  (+ (Op.open (take)) (Op.open (take))))