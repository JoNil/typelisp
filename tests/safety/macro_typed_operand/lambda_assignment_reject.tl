;; The operand assigns to a caller variable, which the lambda it moves into captures.
(defmacro (later [v : unit]) : i64
  `(let
    [f : (-> i64)
      (lambda () : i64
        ,v
        1)]
    (f)))

(define (main) : i64
  (let
    [x : i64 0]
    (+ (later (set! x 1)) x)))