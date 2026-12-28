(import dep as d)

(define (own-pick [comptime T : type] [value : T]) : T
  value)

(define (main) : i64
  (+ (d.pick (type i64) 41) (own-pick (type i64) 1)))