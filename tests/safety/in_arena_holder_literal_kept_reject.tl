(import stdlib.arena)

(defstruct H
  (:lifetimes k)
  (s (& k str))
  (t String))

(defstruct W
  (:lifetimes k)
  (t (in k (H k))))

(define (f [a : (& s (arena.Arena o))] [w : (& k (W k))] [x : (& k str)]) : (in
    o
    (H k))
  (in-arena
    a
    (let
      [r (array (H x "y") w.t)]
      (array-ref r 1))))

(define (main) : i64
  0)