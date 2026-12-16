(defenum Op
  (C)
  (B i64)
  (A i64)
  (E i64)
  (D i64))

(defenum Far
  (Y i64)
  (X i64))

(defenum Q
  (Y i64)
  (X i64))

(defenum Option
  (None)
  (Some i64))

(import ops)

(define (main) : i64
  (ops.run))