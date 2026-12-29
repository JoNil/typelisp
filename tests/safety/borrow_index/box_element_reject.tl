;; The box is an element.
(define (main) : i64
  (let
    [v : (Array (Box (Array i64 2)) 2)
      (array (box (array 0 0)) (box (array 0 0)))]
    (let
      [x
        (&mut
          (array-ref
            (deref (array-ref v 0))
            (let
              [o (replace! (array-ref v 0) (box (array 0 0)))]
              (set! (array-ref v 0) (replace! (array-ref v 1) o))
              1)))]
      [y (&mut (array-ref (deref (array-ref v 1)) 1))]
      (set! (deref x) 7)
      (deref y))))