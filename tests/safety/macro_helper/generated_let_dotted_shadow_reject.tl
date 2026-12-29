;; A generated macro's hygienic let binder shadows dotted comptime.error.
(import stdlib.comptime)

(defmacro (mk) : Decls
  `(defmacro (boom) : i64
    (let
      [comptime : i64 5]
      (comptime.error "msg"))))

(mk)

(define (main) : i64
  (boom))