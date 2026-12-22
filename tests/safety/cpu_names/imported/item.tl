(import leaf)
(import provider.cpuid)

(define (main) : i64
  (- (+ (cpuid) (leaf.user-leaf)) (leaf.user-leaf)))