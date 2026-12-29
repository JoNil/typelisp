(module tl_right)

;; The getter returns a callback that ignores its argument and returns 1.
(unsafe
  (extern (fetch) : (CFunc non-null (-> (Ptr u8) i64)) (:symbol "tl_callee_second")))

;; A self-qualified call, which an importer's alias must not capture.
(define (own [p : (Ptr u8)]) : i64
  ((unsafe
      (tl_right.fetch))
    p))