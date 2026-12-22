(import __tl_default_boundary as sib)
(import sibling_call)

(define (main) : i64
  (+ (sib.cpuid true) (sibling_call.answer)))