(import __tl_default_boundary as sib)
(import imported_sibling_call)

(define (main) : i64
  (+ (sib.cpuid true) (imported_sibling_call.answer)))