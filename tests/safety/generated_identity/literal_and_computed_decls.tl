(defmacro (emit [n : i64]) : Decls
  `(define (answer) : i64
    ,n))

(emit (+ 40 2))

(emit 42)

(define (main) : i64
  (answer))