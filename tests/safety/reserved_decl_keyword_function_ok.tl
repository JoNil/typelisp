;; Only macros reserve declaration keywords: a function and parameter named
;; `test` are called in expression position and still work.
(define (test [test : i64]) : i64
  (+ test 40))

(define (main) : i64
  (test 2))