(defenum Gen
  (Empty)
  (Text i64)
  (Full i64))

(import lifetime)

(define (main) : i64
  (lifetime.run 0))