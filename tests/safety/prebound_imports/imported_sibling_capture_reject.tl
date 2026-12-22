(import __tl_default_boundary as sib)
(import imported_sibling_capture)

(define (main) : i64
  (+ (sib.xgetbv true) (imported_sibling_capture.answer)))