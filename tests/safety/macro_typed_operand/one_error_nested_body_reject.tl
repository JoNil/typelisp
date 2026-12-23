;; One error inside an operand: the last body expression of a `when`.
(defmacro (keep-unit [v : unit]) : i64
  `(begin
    ,v
    1))

(define (main) : i64
  (let
    [x : i64 0]
    (keep-unit (when (< x 1) (set! x 1) 5))))