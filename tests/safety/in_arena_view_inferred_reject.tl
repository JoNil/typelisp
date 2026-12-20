;; Inference must retain the first element's loan until its move is checked.
(import stdlib.arena)
(import stdlib.string)

(defstruct Outer
  (:lifetimes k)
  (t (in k String)))

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (& w (Outer w))]
  [arg : (& v str)]) : (in owner (Array String 2))
  (in-arena
    scratch
    (let
      [items (array w.t (string.copy arg))]
      items)))

(define (main) : i64
  0)