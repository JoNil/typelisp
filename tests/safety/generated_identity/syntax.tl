(define (string-length [_s : String]) : i64
  77)

(defmacro (emit [_keys : Expr ...]) : Decls
  `(define (answer) : i64
    42))

;; The runtime call has no comptime value. It still has a syntax key.
(emit missing (string-length "abcd"))

(emit missing (string-length "abcd"))

(emit missing 4)

(define (main) : i64
  (answer))