(defstruct Key
  (v i64))

(defmacro (emit [_n : Key]) : Decls
  `(define (answer) : i64
    42))