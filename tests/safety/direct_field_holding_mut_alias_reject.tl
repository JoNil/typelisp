;; Extracting a mutable reference from a temporary holding struct keeps the
;; mutable borrow live, so mutating the referent conflicts (E0207).
(defstruct MutHolder
  (:lifetimes r)
  (n i64)
  (p (&mut r (Slice i64))))

(define (bad) : i64
  (let
    [arr : (Array i64 2) (array 1 2)]
    [r (MutHolder 1 (&mut arr)).p]
    (set! (array-ref arr 0) 9)
    (array-ref r 0)))

(define (main) : i64
  (bad))