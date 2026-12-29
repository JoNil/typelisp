;; The index grows the dynamic array that holds the outer element. It would be
;; right, but the outer element is held; `let_first_ok` has the rewrite.
(define (main) : i64
  (let
    [m : (__tl_dyn-array (Array i64 1)) (__tl_make-array (Array i64 1) 1)]
    (let
      [x
        (&mut
          (array-ref
            (array-ref m 0)
            (begin
              (__tl_array-push! m (array 5))
              (__tl_array-push! m (array 5))
              0)))]
      (set! (deref x) 9))
    (array-ref (array-ref m 0) 0)))