;; #12716: a pattern's view of a part that holds a reference is not owned:
;; a box, passed by value.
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

(define (id [k : (Box (K p))]) : (Box (K p))
  k)

(define (go [_a : (& (arena.Arena x))] [b : (&mut x (H x))] [_g : (& x i64)]) : i64
  (match b.e
    [(Y p)
      (let
        [_t (id p)]
        1)]
    [(N) 0]))

(define (main) : i64
  0)