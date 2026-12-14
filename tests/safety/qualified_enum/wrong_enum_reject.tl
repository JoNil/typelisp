(import other)

(define (main) : i64
  (match (other.Missing.A 42)
    [(A n) n]))