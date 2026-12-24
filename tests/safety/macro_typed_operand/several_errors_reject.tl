;; Four errors: an unbound name, an assignment of another type, a `when` condition
;; that is no bool and a bool in a sum. The first one in the file is reported.
(define (g) : i64
  (let
    [x : i64 (+ nope 1)]
    (when (> x 1) (set! x true))
    x))

(define (main) : i64
  (begin
    (when 3 unit)
    (+ 1 true)))