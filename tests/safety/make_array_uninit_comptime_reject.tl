;; __tl_make-array-uninit is disallowed in pure comptime expressions.
(define bad : i64
  (comptime (length (__tl_make-array-uninit i64 2))))

(define (main) : i64
  bad)