(import __tl_default_boundary as sib)
(import imported_defaults)

(define (main) : i64
  (+ (sib.cpuid true) (sib.xgetbv true) (imported_defaults.answer)))