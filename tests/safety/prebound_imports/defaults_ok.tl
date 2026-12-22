(import __tl_default_boundary as sib)
(import defaults)

(define (main) : i64
  (+ (sib.cpuid true) (sib.xgetbv true) (defaults.answer)))