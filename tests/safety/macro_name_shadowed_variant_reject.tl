;; The payload variant is checked though an earlier enum has a plain one.
(defenum First
  (pick)
  (Last))

(defenum Second
  (pick bool bool)
  (Neither))

(defmacro (pick [a : bool] [b : bool]) : Second
  `(Neither))

(define (score [value : Second]) : i64
  (match value
    [(Neither) 2]
    [_ 42]))

(define (main) : i64
  (score (pick false false)))