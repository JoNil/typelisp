;; The arena opens after the parameters and two scopes above the `return`.
(define (make [n : i64]) : (Box i64)
  (with-arena
    a
    (let
      [kept : (Box i64) (box n)]
      (with-arena b (return kept)))))

(define (main) : i64
  (deref (make 42)))