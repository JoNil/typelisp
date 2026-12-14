;; The entry modules declare another `Op` with these variants in another order.
;; A bare variant in a payload position is this module's, so every check returns
;; the code of the variant it was given.
(defenum Op
  (A)
  (B)
  (C))

(defenum Nest
  (L Op)
  (M))

(defenum Deep
  (D Nest))

(defenum View
  (:lifetimes a)
  (Of Op)
  (Ref (& a Op)))

(define (code [op : Op]) : i64
  (match op
    [(Op.A) 1]
    [(Op.B) 2]
    [(Op.C) 3]))

(define (nested [op : Op]) : i64
  (match (Nest.L op)
    [(Nest.L (A)) 1]
    [(Nest.L (B)) 2]
    [(Nest.L (C)) 3]
    [(Nest.M) 4]))

(define (nested-or [op : Op]) : i64
  (match (Nest.L op)
    [(Nest.L (or (A) (B))) 1]
    [(Nest.L (C)) 3]
    [_ 4]))

(define (deep [op : Op]) : i64
  (match (Deep.D (Nest.L op))
    [(D (L (A))) 1]
    [(D (L (B))) 2]
    [(D (L (C))) 3]
    [_ 4]))

(define (borrowed [op : Op]) : i64
  (let
    [nest : Nest (Nest.L op)]
    (match (& nest)
      [(Nest.L (A)) 1]
      [(Nest.L (B)) 2]
      [(Nest.L (C)) 3]
      [_ 4])))

(define (lifetime [op : Op]) : i64
  (match (View.Of op)
    [(View.Of (A)) 1]
    [(View.Of (B)) 2]
    [(View.Of (C)) 3]
    [_ 4]))

(define (own? [op : Op] [want : i64]) : bool
  (and
    (= (code op) want)
    (= (nested op) want)
    (= (deep op) want)
    (= (borrowed op) want)
    (= (lifetime op) want)))

(define (own) : bool
  (and
    (own? (Op.A) 1)
    (own? (Op.B) 2)
    (own? (Op.C) 3)
    (= (nested-or (Op.A)) 1)
    (= (nested-or (Op.B)) 1)
    (= (nested-or (Op.C)) 3)))

(defmacro (expand [value : Expr]) : Expr
  `(match (arms.Nest.L ,value)
    [(arms.Nest.L (A)) 1]
    [(arms.Nest.L (B)) 2]
    [(arms.Nest.L (C)) 3]
    [_ 4]))