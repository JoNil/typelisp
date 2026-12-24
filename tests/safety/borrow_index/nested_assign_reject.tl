;; The index writes the outer element that holds the array. It would be right,
;; but the outer element is held; `let_first_ok` has the rewrite.
(define (main) : i64
  (let
    [m : (Array (Array i64 2) 2) (array (array 1 2) (array 3 4))]
    (let
      [x
        (&mut
          (array-ref
            (array-ref m 0)
            (begin
              (set! (array-ref m 0) (array 5 6))
              1)))]
      (+= (deref x) 3))
    (array-ref (array-ref m 0) 1)))