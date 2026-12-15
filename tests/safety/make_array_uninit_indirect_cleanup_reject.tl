;; __tl_make-array-uninit rejects ZII wrappers that reach custom cleanup hooks.
(define (close [fd : i64]) : unit
  unit)

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close)))

(define (main) : i64
  (let
    [items : (__tl_dyn-array (__tl_dyn-array Handle))
      (unsafe
        (__tl_make-array-uninit (__tl_dyn-array Handle) 4))]
    (length items)))