(import stdlib.comptime)
(import shadow_provider)

(define (main) : i64
  (shadow_provider.take-user 42))