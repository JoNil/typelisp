;; After the lambda, `return` is the function's again.
(define (main) : i64
  (let
    [f
      (lambda () : bool
        (return true))]
    (begin
      (when (f) (return 42))
      (return 1))))