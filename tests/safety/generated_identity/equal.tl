(import equal_dep as dep)

(defmacro (emit [_key : String]) : Decls
  `(define (answer) : i64
    21))

;; The shift's result has the checked width of the left operand, not the count.
(emit
  (if (=
    (cast
      (match 0
        [0 (shl 1 (ann 7 : i8))]
        [_ 0])
      : i64)
    128)
    "128"
    "-128"))

(emit "128")

(define (main) : i64
  (+ (answer) (dep.answer)))