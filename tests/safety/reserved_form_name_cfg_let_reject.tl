;; A local function value named `cfg` could not be called either.
(define (pick [flag : bool] [a : i64] [b : i64]) : i64
  (if flag
    a
    b))

(define (main) : i64
  (let
    [verbose true]
    [cfg pick]
    (cfg verbose 20 30)))