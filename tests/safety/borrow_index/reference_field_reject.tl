;; A reference in a field: `x` would alias `y`.
(defstruct R
  (:lifetimes r)
  (s (&mut r (Array i64 2)))
  (w (&mut r (Array i64 2))))

(define (main) : i64
  (let
    [m : (Array i64 2) (array 0 0)]
    [n : (Array i64 2) (array 0 0)]
    (let
      [h (R (&mut m) (&mut n))]
      (let
        [x
          (&mut
            (array-ref
              h.s
              (let
                [o h.s]
                (set! h.s h.w)
                (set! h.w o)
                1)))]
        [y (&mut (array-ref h.w 1))]
        (set! (deref x) 7)
        (deref y)))))