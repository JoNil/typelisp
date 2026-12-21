;; A runtime binding named like a layout query shadows it inside comptime as at
;; run time; its value is not available at compile time.
(define (main) : i64
  (let
    [size-of
      (lambda ([_t : Expr]) : i64
        8)]
    (comptime (size-of (type i64)))))