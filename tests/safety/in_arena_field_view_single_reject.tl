(import stdlib.arena)

(defstruct Outer
  (:lifetimes k)
  (t (in k String)))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& w (Outer w))]) : (in
    owner
    (Array String 1))
  (in-arena scratch (array w.t)))

(define (main) : i64
  0)