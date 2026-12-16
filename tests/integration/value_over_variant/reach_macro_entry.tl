;; `reach.tl`'s templates where the entry module declares an enum of the same name
;; with another variant order, under a local of that name.
(import reach)
(import star_enums)

(defenum Owned
  (U String)
  (Q i64)
  (D))

(defenum Plain
  (T i64)
  (C))

;; lint-allow: local-name-case -- shadows the enum
(define (run [Owned : i64] [Plain : i64]) : i64
  (let
    [o (reach.make-owned)]
    (+
      (star_enums.finish o)
      (+ (star_enums.plain-score (reach.borrow-plain)) (+ Owned Plain)))))

(define (main) : i64
  (if (= (run 10 20) 131)
    42
    1))