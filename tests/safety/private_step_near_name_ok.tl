;; Only the exact names are private: a longer one is an ordinary name, written or
;; made by a macro.
(import stdlib.comptime)

(defmacro (bind-near [value : Expr]) : i64
  (comptime.expr-let-scope
    "__tl_for-owned-stepper"
    value
    `(+ ,(comptime.expr-var "__tl_for-owned-stepper") 1)))

(define (main) : i64
  (let
    [__tl_array-take!! : i64 40]
    (bind-near (+ __tl_array-take!! 1))))