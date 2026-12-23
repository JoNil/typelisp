;; #12716: a pattern's view of a part that holds a reference is not owned:
;; bound by a nested pattern.
(import stdlib.arena)

(defstruct K
  (:lifetimes p)
  (g (& p i64))
  (e (Box i64)))

(defstruct S
  (:lifetimes p)
  (k (K p))
  (n i64))

(defenum E
  (:lifetimes p)
  (Y (S p))
  (N))

(defstruct H
  (:lifetimes p)
  (e (E p)))

(define (go [_a : (& (arena.Arena x))] [b : (&mut x (H x))] [_g : (& x i64)]) : i64
  (match b.e
    [(Y (S p _))
      (let
        [_t (box p)]
        1)]
    [(N) 0]))

(define (main) : i64
  0)