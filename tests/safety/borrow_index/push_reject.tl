;; A push onto an indexed array borrows it.
(define (main) : i64
  (let
    [b : (Box (Array (__tl_dyn-array i64) 2))
      (box (array (__tl_make-array i64 1) (__tl_make-array i64 1)))]
    [c : (Box (Array (__tl_dyn-array i64) 2))
      (box (array (__tl_make-array i64 1) (__tl_make-array i64 1)))]
    (__tl_array-push!
      (array-ref
        (deref b)
        (let
          [o b]
          (set! b c)
          (set! c o)
          1))
      7)
    (length (array-ref (deref c) 1))))