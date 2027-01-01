;; `return` in a lambda returns from the lambda, so its type counts.
(define (main) : i64
  (let
    [f
      (lambda () : bool
        (return 42))]
    (if (f)
      1
      0)))