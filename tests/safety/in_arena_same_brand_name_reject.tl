(import stdlib.arena)

(defstruct Outer
  (:lifetimes k)
  (t (in k String)))

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (& owner (Outer owner))]) : (in owner (Array String 1))
  (in-arena
    scratch
    (let
      [t : String w.t]
      [u : String t]
      (array u))))

(define (main) : i64
  0)