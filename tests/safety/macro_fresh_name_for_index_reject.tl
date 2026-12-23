;; A macro in the body of a `for` cannot assign the loop's own index variable.
(import stdlib.comptime)

(defmacro (assign-index) : unit
  (comptime.expr-set-var
    (comptime.syntax-name-fresh "__for_owned_index_0")
    `(cast 0 : i64)))

(define (main) : i64
  (let
    [items : (Array String 2) (array "a" "b")]
    (for [_item items]
      (assign-index))
    42))