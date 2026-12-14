;; The path's last segment is also a top-level module with its own `E`.
(defenum E
  (A u8)
  (B))

(define (own) : bool
  (match (nested.gen.E.A 42)
    [(nested.gen.E.A n) (and (= (- n 43) 255) (= n 42))]
    [nested.gen.E.B false]))

(defmacro (expand [value : Expr]) : Expr
  `(match (nested.gen.E.A ,value)
    [(nested.gen.A n) (= (- n 43) 255)]
    [nested.gen.E.B false]))