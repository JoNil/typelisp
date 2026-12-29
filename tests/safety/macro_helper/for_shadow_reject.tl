;; A for loop binder shadowing a helper module alias is refused at expansion time.
(import stdlib.comptime)
(import stdlib.iterator)

(defmacro (boom) : i64
  (begin
    (for [comptime (iterator.range 0 1)]
      (comptime.error "msg"))
    `1))

(define (main) : i64
  (boom))