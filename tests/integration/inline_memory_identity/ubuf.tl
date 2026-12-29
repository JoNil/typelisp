;; Two declarations spelled like `stdlib.atomic` operations.
(import stdlib.atomic)

(unsafe
  (extern (atomic-i64-load
    [items : (& source atomic.AtomicI64Buffer)]
    [index : i64]) : i64 (:symbol "my_buf_load")))

(define (atomic-i32-load [a : i64] [b : i64]) : i64
  (+ a b))