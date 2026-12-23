;; Leaving the first sibling restores the older x below y.
(import stdlib.string)

(define (g [comptime n : i64]) : i64
  n)

(define (main) : i64
  (let
    [x : i64 1]
    [y : i64 2]
    (+
      (let
        [x : i64 3]
        (+ x (g (string.string-length "abc"))))
      (g (+ x y)))))