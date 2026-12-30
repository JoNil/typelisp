;; #12655/#12657: repointing a reassigned mutable reference variable in a
;; sibling call argument while an implicit reborrow of it is reserved must fail.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (a M)
  (b M))

(define (take-pair [m : (&mut M)] [k : i64]) : i64
  (+ m.a k))

(define (main) : i64
  (let
    [g (G (M 1 (box 1)) (M 2 (box 2)))]
    [r (&mut g.a)]
    (take-pair
      r
      (begin
        (set! r (&mut g.b))
        0))))