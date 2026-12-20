(import stdlib.arena)

(defstruct Wrapped
  (text String))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (repack
  [a : (& v (arena.Arena r))]
  [_w : (& k Wrapped)]
  [t : (in k String)]) : (in r (Array String 1))
  (in-arena
    a
    (let
      [u t]
      (array u))))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (in-arena scratch (repack scratch w (get w))))