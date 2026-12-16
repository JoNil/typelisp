;; `nest.Grade` is this enum and the module `nest/Grade.tl`; `Mark` is this enum
;; and the module `Mark.tl`.
(defenum Grade
  (C)
  (T i64))

(defenum Mark
  (D)
  (U i64))

(define (grade-score [g : (& _ Grade)]) : i64
  (match g
    [(C) 100]
    [(T n) n]))

(define (mark-score [m : (& _ Mark)]) : i64
  (match m
    [(D) 200]
    [(U n) n]))