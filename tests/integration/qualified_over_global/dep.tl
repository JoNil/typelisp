(import stdlib.string)

(defstruct Pair
  (x i64)
  (y i64))

(define n : i64
  3)
(define s : String
  "abc")
(define pair : Pair
  (Pair 7 8))

(define (f [a : i64]) : i64
  (+ a 100))

(define (text-length [text : (& str)]) : i64
  (string.string-length text))

(define (pick [comptime T : type] [value : T] [_p : Pair]) : T
  value)