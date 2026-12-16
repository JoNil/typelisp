;; `Op` is both an import alias and a local enum. In an expression the module's
;; value wins; a pattern can only name the enum's variant.
(import fns as Op)

(defenum Op
  (A i64)
  (B i64)
  (C))

(defenum Wrap
  (P Op))

(defstruct Holder
  (res Op.Res)
  (n i64))

(define initialized : Op.Res
  Op.C)

(defmacro (mk-c) : Expr
  `Op.C)

(defmacro (borrow-c) : Expr
  `(& Op.C))

(defmacro (mk-a) : Expr
  `(Op.A 3))

(define (pick [first? : bool]) : Op.Res
  (if first?
    Op.C
    (Op.A 3)))

(define (from-let) : i64
  (let
    [c Op.C]
    [a (Op.A 3)]
    (+ (Op.score c) (Op.score a))))

(define (from-field) : i64
  (let
    [h (Holder Op.C 1)]
    (+ (Op.score h.res) h.n)))

(define (from-match) : i64
  (match Op.C
    [(Z) 50]
    [(Y _) 51]
    [(W n) n]))

(define (from-macro) : i64
  (let
    [c (mk-c)]
    [a (mk-a)]
    (+ (Op.score c) (Op.score a))))

;; lint-allow: local-name-case -- shadows the alias
(define (from-macro-under-local [Op : i64]) : i64
  (let
    [c (mk-c)]
    [a (mk-a)]
    (+ (total c a) Op)))

(define (total [c : Op.Res] [a : Op.Res]) : i64
  (+ (Op.score c) (Op.score a)))

(define (pattern [o : Op]) : i64
  (match o
    [(Op.A n) n]
    [(Op.B n) (+ n 50)]
    [(Op.C) 30]))

(define (nested-pattern [w : Wrap]) : i64
  (match w
    [(Wrap.P (Op.A n)) n]
    [(Wrap.P (Op.C)) 30]
    [_ 60]))

;; 42, or the number of the first wrong form.
(define (run) : i64
  (cond
    [(!= (Op.score Op.C) 17) 1]
    [(!= (Op.borrowed-score (& Op.C)) 17) 2]
    [(!= (from-let) 20) 3]
    [(!= (from-field) 18) 4]
    [(!= (from-match) 7) 5]
    [(!= (+ (Op.score (pick true)) (Op.score (pick false))) 20) 6]
    [(!= (Op.borrowed-score (& initialized)) 17) 7]
    [(!= (from-macro) 20) 8]
    [(!= (from-macro-under-local 0) 20) 9]
    [(!= (+ (pattern (A 4)) (pattern C)) 34) 10]
    [(!= (+ (nested-pattern (Wrap.P (A 4))) (nested-pattern (Wrap.P C))) 34) 11]
    [(!= (Op.borrowed-score (borrow-c)) 17) 12]
    [(!=
        (match (& Op.C)
          [(W n) n]
          [_ 50])
        7)
      13]
    [else 42]))