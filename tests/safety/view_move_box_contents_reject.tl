;; #12716: a pattern's view of a part that holds a reference is not owned:
;; the contents of a box, passed by value.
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

(define (eat [_k : (K p)]) : i64
  1)

(define (go [_a : (& (arena.Arena x))] [b : (&mut x (H x))] [_g : (& x i64)]) : i64
  (match b.e
    [(Y p) (eat (deref p))]
    [(N) 0]))

(define (main) : i64
  0)