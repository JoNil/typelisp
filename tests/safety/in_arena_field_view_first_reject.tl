(import stdlib.arena)
(import stdlib.string)

(defstruct Outer
  (:lifetimes k)
  (t (in k String)))

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (& w (Outer w))]
  [arg : (& v str)]) : (in owner (Array String 2))
  (in-arena scratch (array w.t (string.copy arg))))

(define (main) : i64
  0)