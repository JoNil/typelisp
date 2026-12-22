;; The cleanup takes a `&mut` by value, so it may write what the result refers to.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (z i64))

(define (clear [r : (&mut G)]) : unit
  (set! r.m.a 9))

(define (get [g : (&mut src G)]) : (& src i64)
  (with ([r g clear]) (return (& r.m.a))))

(define (main) : i64
  (let
    [g (G (M 1 (box 2)) 3)]
    (deref (get (&mut g)))))