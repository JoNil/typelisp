;; #12626: a comptime function does not let a hand-written vector module in.
(import comptime_vector_lib as fake)

(define (triple [comptime n : i64]) : i64
  (* 3 n))

(define (main) : i64
  (+ (triple 14) (fake.one)))