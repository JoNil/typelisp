;; __tl_make-array-uninit allocates in the active arena and cannot escape it.
(define (escape) : (__tl_dyn-array i64)
  (with-arena
    scoped
    (unsafe
      (__tl_make-array-uninit i64 4))))

(define (main) : i64
  (length (escape)))