;; The argument's let hides x. The caller's string is absent in the template.
(import stdlib.string)

(define (g [comptime n : i64]) : i64
  n)

(define (outer [comptime n : i64]) : i64
  (g (+ n (string.string-length "a"))))

(define (main) : i64
  (let
    [string : i64 1]
    [x : i64 2]
    (+
      (+ string x)
      (outer
        (let
          [x : i64 38]
          x)))))