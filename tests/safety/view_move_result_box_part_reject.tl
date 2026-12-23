;; #12716: a pattern's view of a part that holds a reference is not owned:
;; a part of one, given as the function result.
(import stdlib.arena)

(defstruct K
  (:lifetimes p)
  (g (& p i64))
  (e (Box i64)))

(defenum E
  (:lifetimes p)
  (Y (Box (K p)))
  (N))

(defstruct H
  (:lifetimes p)
  (e (E p)))

(define (go [a : (& (arena.Arena x))] [b : (&mut x (H x))] [g : (& x i64)]) : (in
    x
    (K x))
  (match b.e
    [(Y p) (deref p)]
    [(N) (in-arena a (K g (box 3)))]))

(define (main) : i64
  0)