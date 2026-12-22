(import __tl_default_boundary as sib)
(import sibling_capture)

(define (main) : i64
  (+ (sib.xgetbv true) (sibling_capture.answer)))