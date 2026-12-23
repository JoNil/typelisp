;; #12716: a pattern's view of a part that holds a reference is not owned:
;; an array of values that hold a reference.
(import stdlib.arena)

(defstruct K
  (:lifetimes p)
  (g (& p i64))
  (e (Box i64)))

(defenum E
  (:lifetimes p)
  (Y (Array (K p) 2))
  (N))

(defstruct H
  (:lifetimes p)
  (e (E p)))

(define (go [_a : (& (arena.Arena x))] [b : (&mut q (H x))] [_g : (& x i64)]) : i64
  (match b.e
    [(Y p)
      (let
        [_t (box p)]
        1)]
    [(N) 0]))

(define (main) : i64
  0)