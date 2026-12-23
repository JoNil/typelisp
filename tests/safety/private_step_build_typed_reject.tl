;; Only a stdlib macro may build an owned loop's parts.
(import stdlib.comptime)

(defmacro (build [items : Expr]) : Expr
  (let
    [src (comptime.expr-var (comptime.syntax-name-fresh "src"))]
    [idx (comptime.expr-var (comptime.syntax-name-fresh "idx"))]
    (comptime.expr-for-owned-step-typed
      src
      idx
      items
      `i64
      (comptime.expr-bool true)
      `unit)))

(define (main) : i64
  (build 0)
  0)
