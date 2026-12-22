(import leaf)
(import provider.*)

(define (main) : i64
  (- (+ (cpuid) (leaf.user-leaf)) (leaf.user-leaf)))