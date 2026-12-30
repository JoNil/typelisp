;; #12655/#12657: repointing a `&mut` reference variable in the RHS of an
;; array-element store through that reference must reject (prevents UAF).
(defstruct Pair
  (a (Box (Array i64 2)))
  (b (Box (Array i64 2))))

(define (main) : i64
  (let
    [p (Pair (box (array 1 2)) (box (array 3 4)))]
    [r (&mut (deref p.a))]
    (set!
      (array-ref r 0)
      (begin
        (set! r (&mut (deref p.b)))
        (set! p.a (box (array 10 20)))
        99))
    (+ (array-ref (deref p.a) 0) (array-ref (deref p.b) 0))))