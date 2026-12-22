(import leaf)
(import provider.answer as cpuid)

(define (main) : i64
  (- (+ (cpuid) (leaf.user-leaf)) (leaf.user-leaf)))