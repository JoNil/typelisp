;; A struct constructor named like a compile-time helper is a declaration
;; inside comptime, never `string-append`.
(defstruct append
  (a i64)
  (b i64))

(define (main) : i64
  (let
    [v : append (comptime (append 40 2))]
    (+ v.a v.b)))