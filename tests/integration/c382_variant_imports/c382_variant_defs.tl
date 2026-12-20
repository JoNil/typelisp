;; Provider declarations for the #12148 imported-variant fixtures.
(defenum Slot
  (Full i64)
  (Empty))

(defenum Payload
  (Mk i64)
  (No))

(define (payload-value [p : Payload]) : i64
  (match p
    [(Mk n) n]
    [No 0]))

(defenum Nullary
  (On)
  (Neither))

(define (nullary-value [n : Nullary]) : i64
  (match n
    [(On) 1]
    [(Neither) 7]))

(defenum Choice
  (First i64)
  (Second i64)
  (Left)
  (Right))