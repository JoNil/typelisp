;; The index swaps the box in a lambda.
(defstruct H
  (b (Box (Array i64 2)))
  (c (Box (Array i64 2))))

(define (go [h : (&mut H)]) : i64
  (let
    [f
      (lambda ([g : (&mut H)]) : i64
        (let
          [o (replace! g.b (box (array 0 0)))]
          (set! g.b (replace! g.c o))
          1))]
    [x (&mut (array-ref (deref h.b) (f h)))]
    [y (&mut (array-ref (deref h.c) 1))]
    (set! (deref x) 7)
    (deref y)))

(define (main) : i64
  (let
    [h (H (box (array 0 0)) (box (array 0 0)))]
    (go (&mut h))))