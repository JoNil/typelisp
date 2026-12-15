;; A star import brings in what the module declares, not the macro `add-one`
;; that module star-imported itself.
(import star_lib.*)

(define (add-one [a : i64]) : i64
  (- a 1))

(define (main) : i64
  (add-one (two-more 41)))