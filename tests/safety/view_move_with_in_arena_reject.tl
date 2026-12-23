;; #12716: a pattern's view of a part that holds a reference is not owned:
;; given through `in-arena` to a `with`, whose cleanup takes it.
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

(define (close [_k : (K p)]) : unit
  unit)

(define (go [a : (& (arena.Arena x))] [b : (&mut x (H x))] [_g : (& x i64)]) : i64
  (match b.e
    [(Y p) (with ([_k (in-arena a p) close]) 1)]
    [(N) 0]))

(define (main) : i64
  0)