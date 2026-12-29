;; A macro-made struct cannot name an unsafe extern as its :cleanup hook
;; (#12885).
(unsafe
  (extern (c-close [x : i64]) : unit (:symbol "tl_arena_poison_enable")))

(defmacro (make-handle) : Decls
  `(begin
    (defstruct MHandle
      (:cleanup close-mhandle)
      (fd i64 (:cleanup c-close)))))

(make-handle)

(define (main) : i64
  0)