;; Binding a global function value from an unsafe extern without a covering
;; (unsafe ...) expression is rejected with E0209 (#12885).
(unsafe
  (extern (c-close [x : i64]) : unit (:symbol "tl_arena_poison_enable")))

(define close-val : (-> i64 unit)
  c-close)

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-val)))

(define (main) : i64
  0)