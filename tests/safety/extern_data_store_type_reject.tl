(unsafe
  (extern foreign-data (:symbol "foreign_exact") : i64))

(define (main) : unit
  (unsafe
    (set! foreign-data true)))