;; A local named like the checker's former return-type marker does not change
;; what `return` is checked against (#12591).
(define (f [n : i64]) : bool
  (let
    [__tl_return_type : i64 0]
    (return n)))

(define (main) : i64
  (if (f 7)
    1
    2))