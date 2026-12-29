;; Neither initializer gives the other a type.
(define first
  second)
(define second
  first)

(define (main) : i64
  first)