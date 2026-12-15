;; __tl_make-array-uninit requires an unsafe context.
(define (alloc-safe [n : i64]) : (__tl_dyn-array i64)
  (__tl_make-array-uninit i64 n))

(define (main) : i64
  (length (alloc-safe 4)))