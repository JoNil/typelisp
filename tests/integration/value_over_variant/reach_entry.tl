;; `reach.tl`'s forms in the entry module, with the enums imported last.
(import Owned)
(import reach_star as Plain)
(import star_enums.*)
(import reach)

(defmacro (borrow-plain) : Expr
  `(& Plain.C))

(defmacro (make-owned) : Expr
  `(Owned.U 1))

(define (move-owned) : i64
  (let
    [o (Owned.U 1)]
    [d Owned.D]
    (+ (finish o) (finish d))))

(define (move-owned-template) : i64
  (let
    [o (make-owned)]
    (finish o)))

;; The number of the first wrong form, or 0.
(define (check) : i64
  (cond
    [(!= (plain-score (& Plain.C)) 100) 1]
    [(!= (plain-score (borrow-plain)) 100) 2]
    [(!= (plain-score (& (Plain.T 1))) 1) 3]
    [(!= (owned-score (& Owned.D)) 200) 4]
    [(!= (move-owned) 1) 5]
    [(!= (move-owned-template) 1) 6]
    [(!= (+ (Plain.width) (Owned.width)) 8) 10]
    [else 0]))

(define (main) : i64
  (cond
    [(!= (check) 0) (check)]
    [(!= (reach.check) 0) (+ (reach.check) 20)]
    [else 42]))