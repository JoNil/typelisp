;; The substituted f64 value does not meet an f32 branch.
(define (g [comptime x : f32]) : i64
  (cast x : i64))

(define (outer [comptime n : f64]) : i64
  (g
    (if true
      (ann 2.0 : f32)
      n)))

(define (main) : i64
  (outer (ann 42.0 : f64)))