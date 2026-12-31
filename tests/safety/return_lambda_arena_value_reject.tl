;; The lambda's own arena ends at its `return`.
(define (main) : i64
  (let
    [f
      (lambda () : (Box i64)
        (with-arena a (return (box 42))))]
    (deref (f))))