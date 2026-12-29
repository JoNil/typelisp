(define (own-pick [comptime T : type] [value : T]) : T
  value)

(define (main) : i64
  (own-pick))