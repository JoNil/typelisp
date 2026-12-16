(defenum Op
  (A i64)
  (C))

(define (score [o : Op]) : i64
  (match o
    [(A n) n]
    [(C) 99]))