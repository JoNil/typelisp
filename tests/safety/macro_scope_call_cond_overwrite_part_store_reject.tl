;; Conditionally overwriting a move-aware owner in a later argument leaves the
;; owner moved on the untaken branch, so a subsequent partial field store must
;; still be rejected (#13472).
(import stdlib.comptime)

(defstruct Pair
  (a String)
  (b String))

(define (close-pair [_p : Pair]) : unit
  unit)

(define (eat2-pair [_p : Pair] [_n : i64]) : unit
  unit)

(defmacro (owning-pair [c : ExprBindingClause] [body : Expr]) : unit
  (comptime.expr-resource-scope
    (comptime.expr-binding-clause-name c)
    (comptime.expr-binding-clause-init c)
    `close-pair
    body
    true))

(define (bad [flag : bool]) : unit
  (owning-pair
    [k (Pair "a" "b")]
    (begin
      (eat2-pair
        k
        (if flag
          (begin
            (set! k (Pair "c" "d"))
            0)
          0))
      (set! k.a "e")
      (set! k.b "f"))))

(define (main) : i64
  (begin
    (bad false)
    0))