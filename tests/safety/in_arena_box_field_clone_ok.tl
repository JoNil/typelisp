(import stdlib.clone)
(import stdlib.arena)
(import stdlib.string)

(defstruct W
  (:lifetimes k)
  (t (in k (Box String))))

(define (f [a : (& s (arena.Arena o))] [w : (& k (W k))]) : (in
    o
    (Array (Box String) 2))
  (in-arena
    a
    (let
      [r (array (box (string.copy "y")) (clone.deep w.t))]
      r)))

(define (main) : i64
  (let
    [a (arena.make)]
    [b (arena.make)]
    [w (in-arena b (W (box (string.copy "x"))))]
    [items (f (& a) (& w))]
    (set! (deref (array-ref items 1)) "changed")
    (let
      [n (string.string-length (& (deref w.t)))]
      (arena.destroy-safe! a)
      (arena.destroy-safe! b)
      n)))