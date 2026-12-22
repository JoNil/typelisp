(defmacro (emit [_keys : i64 ...]) : Decls
  `(define (answer) : i64
    21))

(defmacro (amount) : i64
  `(cast
    (match 0
      [0 (shl 1 (ann 7 : i8))]
      [_ 0])
    : i64))

(emit 1 128)

(emit 1 (amount))