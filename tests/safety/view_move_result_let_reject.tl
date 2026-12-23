;; #12716: a pattern's view of a part that holds a reference is not owned:
;; given as the function result under a second name.
(import stdlib.arena)

(defstruct K
  (:lifetimes p)
  (g (& p i64))
  (e (Box i64)))

(defenum E
  (:lifetimes p)
  (Y (K p))
  (N))

(defstruct H
  (:lifetimes p)
  (e (E p)))

(define (go [a : (& (arena.Arena x))] [b : (&mut x (H x))] [g : (& x i64)]) : (in
    x
    (K x))
  (match b.e
    [(Y p)
      (let
        [q p]
        q)]
    [(N) (in-arena a (K g (box 3)))]))

(define (main) : i64
  0)