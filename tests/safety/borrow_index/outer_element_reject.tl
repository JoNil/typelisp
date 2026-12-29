;; An element of a dynamic array holds the inner array: `x` would be in `w`.
(define (table) : (__tl_dyn-array (__tl_dyn-array i64))
  (let
    [m (__tl_make-array (__tl_dyn-array i64) 1)]
    (set! (array-ref m 0) (__tl_make-array i64 2))
    m))

(define (main) : i64
  (let
    [v (table)]
    [w (table)]
    (let
      [x
        (&mut
          (array-ref
            (array-ref v 0)
            (let
              [o v]
              (set! v w)
              (set! w o)
              1)))]
      (set! (deref x) 7))
    (array-ref (array-ref w 0) 1)))