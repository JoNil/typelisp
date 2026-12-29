(module family_root)

(unsafe
  (extern (c-close [x : i64]) : unit (:symbol "tl_arena_poison_enable")))

(unsafe
  (define (fn-close [x : i64]) : unit
    (unsafe
      (c-close x))))

(defstruct WrappedHandle
  (:cleanup close-wrapped)
  (fd i64 (:cleanup fn-close)))

(define (make-wrapped [fd : i64]) : WrappedHandle
  (WrappedHandle fd))