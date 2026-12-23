;; A sequential binder does not cover its own initializer.
(define (g [comptime n : i64]) : i64
  n)

(define (main) : i64
  (let
    [x : i64 1]
    (g
      (let
        [x : i64 (+ x 1)]
        x))))