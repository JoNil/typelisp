(define (string-length [_s : String]) : i64
  77)

(defmacro (emit [_key : String]) : Decls
  `(define (answer) : i64
    42))

(emit "4")

(emit
  (if (= (string-length "abcd") 4)
    "4"
    "77"))

(define (main) : i64
  (answer))