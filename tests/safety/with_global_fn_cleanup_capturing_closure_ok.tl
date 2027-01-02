;; #12937: a top-level function variable holding a capturing closure must be
;; loaded and invoked via indirect closure dispatch as a `with` cleanup.
(define total : i64
  0)

(define (make-closer [bias : i64] [scale : i64]) : (-> i64 unit)
  (lambda ([n : i64]) : unit
    (set! total (+ total (+ (* n scale) bias)))))

(define capturing-closer : (-> i64 unit)
  (make-closer 12 3))

(define (main) : i64
  (begin
    (with ([n 10 capturing-closer]) unit)
    total))