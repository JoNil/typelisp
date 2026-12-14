(import lone)

(defenum E
  (A i64))

(define (main) : i64
  (match (lone.E.A 42)
    [(A n) n]))