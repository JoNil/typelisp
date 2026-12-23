;; #12716: a pattern's view of a part that holds a reference is not owned:
;; a box, stored by `replace!`.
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

(define (mk [g : (& x i64)]) : (Box (K x))
  (box (K g (box 3))))

(define (go [a : (& (arena.Arena x))] [b : (&mut x (H x))] [g : (& x i64)]) : i64
  (match b.e
    [(Y p)
      (let
        [t (in-arena a (mk g))]
        [_o (replace! t p)]
        1)]
    [(N) 0]))

(define (main) : i64
  0)