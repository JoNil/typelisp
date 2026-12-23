;; #12716: a pattern's view of a part that holds a reference is not owned:
;; passed by value.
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

(define (keep [_a : (& (arena.Arena x))] [k : (in x (K x))]) : (in x (K x))
  k)

(define (go [a : (& (arena.Arena x))] [b : (&mut x (H x))] [_g : (& x i64)]) : i64
  (match b.e
    [(Y p)
      (let
        [_t (keep a p)]
        1)]
    [(N) 0]))

(define (main) : i64
  0)