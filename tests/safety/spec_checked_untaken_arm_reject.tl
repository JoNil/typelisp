;; An ill-typed comptime argument is rejected like its runtime twin, even in
;; an arm that is never taken.
(define (g [comptime n : i64]) : i64
  n)

(define (other [comptime T : type] [x : T]) : T
  x)

(define (main) : i64
  (g
    (if true
      42
      (other (type bool) false))))