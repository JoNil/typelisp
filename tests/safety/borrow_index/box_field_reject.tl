;; The box is a field.
(defstruct H
  (b (Box (Array i64 2)))
  (c (Box (Array i64 2))))

(define (main) : i64
  (let
    [h (H (box (array 0 0)) (box (array 0 0)))]
    (let
      [x
        (&mut
          (array-ref
            (deref h.b)
            (let
              [o h.b]
              (set! h.b h.c)
              (set! h.c o)
              1)))]
      [y (&mut (array-ref (deref h.c) 1))]
      (set! (deref x) 7)
      (deref y))))