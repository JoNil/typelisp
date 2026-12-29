;; A primitive `__tl_array-push!` inside a primitive index (`array` + `length`)
;; must still hold the boxed dynamic array.
(define (main) : i64
  (let
    [b : (Box (__tl_dyn-array i64)) (box (__tl_make-array i64 1))]
    (let
      [x
        (&mut
          (array-ref
            (deref b)
            (- (length (array (__tl_array-push! (deref b) 9))) 1)))]
      (set! (deref x) 7))
    (array-ref (deref b) 0)))