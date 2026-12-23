;; A template function is specialized from user source.
(define (take-first
  [comptime count : i64]
  [items : (__tl_dyn-array String)]
  [live : (__tl_dyn-array bool)]) : i64
  (__tl_array-take! items live 0)
  count)

(define (main) : i64
  (take-first 2 (__tl_make-array String 1) (__tl_make-array bool 1)))
