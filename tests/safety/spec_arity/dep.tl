(define (pick [comptime T : type] [value : T]) : T
  value)

(define (single [comptime n : i64]) : i64
  n)

(define (plain [a : i64] [b : i64]) : i64
  (+ a b))