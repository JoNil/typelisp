(defmacro (bump [v : i64]) : i64
  `(+ ,v 1))

(define (answer) : i64
  39)

(define (main) : i64
  (let
    [total : i64 0]
    [one : i64 1]
    (for [x (array answer)]
      [and (array one)]
      [if (array one)]
      [bump (array one)]
      (set! total (+ (x) and if bump)))
    total))