;; An arena around the lambda outlives a `return` in it.
(define (main) : i64
  (with-arena
    a
    (let
      [f
        (lambda () : i64
          (return (deref (box 42))))]
      (f))))