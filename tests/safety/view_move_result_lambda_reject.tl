;; #12716: a pattern's view of a part that holds a reference is not owned:
;; given as a lambda's result.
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

(define (go [a : (& (arena.Arena x))] [b : (&mut x (H x))] [g : (& x i64)]) : i64
  (let
    [f
      (lambda ([c : (& (arena.Arena x))] [d : (&mut x (H x))] [h : (& x i64)]) : (in
          x
          (K x))
        (match d.e
          [(Y p) p]
          [(N) (in-arena c (K h (box 3)))]))]
    [u (f a b g)]
    (deref u.e)))

(define (main) : i64
  0)