;; Type-level (:cleanup name) defines a synthesized cleanup function and cannot
;; reuse the name of an unsafe extern (#12885).
(unsafe
  (extern (close-handle [x : i64]) : unit (:symbol "tl_arena_poison_enable")))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64))

(define (main) : i64
  0)