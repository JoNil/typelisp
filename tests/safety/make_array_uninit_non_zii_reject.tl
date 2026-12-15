;; __tl_make-array-uninit rejects non-ZII element types even inside unsafe.
(define (main) : i64
  (let
    [items : (__tl_dyn-array (Box i64))
      (unsafe
        (__tl_make-array-uninit (Box i64) 4))]
    (length items)))