;; Nothing is bound between the function, its arena and the `return`.
(define (make) : (Box i64)
  (with-arena a (return (box 42))))

(define (main) : i64
  (deref (make)))