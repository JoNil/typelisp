;; A mutable view of what the `with` itself owns must not leave it.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (z i64))

(define (drop [_g : G]) : unit
  (begin))

(define (main) : i64
  (let
    [v (with ([h (G (M 1 (box 2)) 3) drop]) (&mut h).m)]
    v.a))