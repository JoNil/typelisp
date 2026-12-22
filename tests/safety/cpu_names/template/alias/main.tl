(import mac)
(import dep.answer as cpuid)

(define (main) : i64
  (- (+ (cpuid) (mac.leaf)) (mac.leaf)))