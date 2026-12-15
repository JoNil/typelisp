(import owned as Op)

(defenum Op
  (A i64)
  (B)
  (C))

(define (take) : i64
  (match Op.B
    [(Empty) 0]
    [(Full n) (deref n)]))

(define (main) : i64
  (+ (take) (take)))