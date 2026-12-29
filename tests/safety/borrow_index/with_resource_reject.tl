;; A borrow a `with` resource keeps.
(defstruct G
  (:lifetimes r)
  (p (&mut r i64)))

(define (hold [p : (&mut r i64)]) : (G r)
  (G p))

(define (release [_g : (G r)]) : unit
  unit)

(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (with
      ([x
          (hold
            (&mut
              (array-ref
                (deref b)
                (let
                  [o b]
                  (set! b c)
                  (set! c o)
                  1))))
          release])
      (let
        [y (&mut (array-ref (deref c) 1))]
        (set! (deref x.p) 7)
        (deref y)))))