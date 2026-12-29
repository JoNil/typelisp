;; The index swaps the box through a name made before the borrow. That name
;; still borrows the box, so the borrow itself is refused.
(defstruct H
  (b (Box (Array i64 2)))
  (c (Box (Array i64 2))))

(define (swap!
  [x : (&mut (Box (Array i64 2)))]
  [y : (&mut (Box (Array i64 2)))]) : i64
  (let
    [o (replace! (deref x) (box (array 0 0)))]
    (set! (deref x) (replace! (deref y) o))
    1))

(define (go [h : (&mut H)]) : i64
  (let
    [r (&mut h.b)]
    [x (&mut (array-ref (deref h.b) (swap! r (&mut h.c))))]
    [y (&mut (array-ref (deref h.c) 1))]
    (set! (deref x) 7)
    (deref y)))

(define (main) : i64
  (let
    [h (H (box (array 0 0)) (box (array 0 0)))]
    (go (&mut h))))