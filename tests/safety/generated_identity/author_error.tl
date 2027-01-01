(defmacro (bad) : i64
  `(comptime-error "author says no"))

(defmacro (emit [_n : i64]) : Decls
  `(define (answer) : i64
    42))

(emit (bad))

(define (main) : i64
  (answer))