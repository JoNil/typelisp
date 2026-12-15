;; __tl_make-array-uninit traps via tl_oob_abort on n * sizeof(T) overflow.
(define (huge-len [x : i64]) : i64
  (+ x 4611686018427387904))

(define (main) : i64
  (let
    [n : i64 (huge-len 0)]
    [items : (__tl_dyn-array i64)
      (unsafe
        (__tl_make-array-uninit i64 n))]
    (length items)))