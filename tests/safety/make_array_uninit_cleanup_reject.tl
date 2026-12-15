;; __tl_make-array-uninit rejects types with custom cleanup hooks.
(define (close [fd : i64]) : unit
  unit)

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close)))

(define (main) : i64
  (let
    [items : (__tl_dyn-array Handle)
      (unsafe
        (__tl_make-array-uninit Handle 4))]
    (length items)))