(import stdlib.arena)
(import stdlib.string)

(defstruct Outer
  (:lifetimes k)
  (t (in k String)))

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (& loan (Outer contents))]
  [arg : (& v str)]) : (in owner (Array String 2))
  (in-arena
    scratch
    (let
      [t w.t]
      (array t (string.copy arg)))))

(define (main) : i64
  0)