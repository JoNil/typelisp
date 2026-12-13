;; A local function value named `replace!` has no qualified spelling.
(define (add [a : i64] [b : i64]) : i64
  (+ a b))

(define (main) : i64
  (let
    [x : i64 1]
    [replace! add]
    (replace! x 5)))