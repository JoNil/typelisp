;; A field of the element the index selects.
(defstruct P
  (e i64)
  (f i64))

(define (main) : i64
  (let
    [b : (Box (Array P 2)) (box (array (P 0 0) (P 0 0)))]
    [c : (Box (Array P 2)) (box (array (P 0 0) (P 0 0)))]
    (let
      [x
        (&mut
          (array-ref
            (deref b)
            (let
              [o b]
              (set! b c)
              (set! c o)
              1)).f)]
      [y (&mut (array-ref (deref c) 1).f)]
      (set! (deref x) 7)
      (deref y))))