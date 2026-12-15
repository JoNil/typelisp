;; __tl_make-array-uninit traps via tl_oob_abort on negative length.
(define (neg-len [x : i64]) : i64
  (- x 10))

(define (main) : i64
  (let
    [n : i64 (neg-len 5)]
    [items : (__tl_dyn-array i64)
      (unsafe
        (__tl_make-array-uninit i64 n))]
    (length items)))