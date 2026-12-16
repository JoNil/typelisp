;; `ops.tl` for an enum with a lifetime: taking the entry's `Gen` failed to lower.
(defenum Op
  (A i64)
  (B i64))

(defenum Gen
  (:lifetimes a)
  (Full (& a Op))
  (Text String)
  (Empty))

(defmacro (mk-a) : Expr
  `(Op.A 42))

(defmacro (mk-full [op : Expr]) : Expr
  `(Gen.Full ,op))

;; lint-allow: local-name-case -- shadows the enum
(define (run [Gen : i64]) : i64
  (let
    [o (mk-a)]
    [g (mk-full (& o))]
    (match (& g)
      [(Full op)
        (match op
          [(A x) (+ x Gen)]
          [_ 90])]
      [_ 91])))