;; A primitive `__tl_array-push!` inside a primitive index (`array` + `length`)
;; must still hold the outer dynamic array.
(define (main) : i64
  (let
    [m : (__tl_dyn-array (Array i64 1)) (__tl_make-array (Array i64 1) 1)]
    (let
      [x
        (&mut
          (array-ref
            (array-ref m 0)
            (- (length (array (__tl_array-push! m (array 5)))) 1)))]
      (set! (deref x) 7))
    (array-ref (array-ref m 0) 0)))