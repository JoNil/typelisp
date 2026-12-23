;; A macro in the body of a `for` cannot assign the loop's own done variable.
(import stdlib.comptime)

(defmacro (assign-done) : unit
  (comptime.expr-set-var (comptime.syntax-name-fresh "__for_done_0") `false))

(define (main) : i64
  (let
    [items : (Array String 2) (array "a" "b")]
    (for [_item items]
      (assign-done))
    42))