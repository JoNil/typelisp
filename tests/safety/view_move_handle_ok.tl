;; #12716: a part that is a `&mut` is the reference itself, not a view of a
;; part that holds one: bound by a match through `&mut`, it may join and move.
(import stdlib.arena)

(defenum E
  (:lifetimes p)
  (Y (in p (&mut p i64)))
  (N))

(defstruct H
  (:lifetimes p)
  (e (E p)))

(define (join
  [_a : (& (arena.Arena x))]
  [b : (&mut x (H x))]
  [z : (in x (&mut x i64))]
  [c : bool]) : i64
  (match b.e
    [(Y p)
      (let
        [y
          (if c
            z
            p)]
        (set! (deref y) 9)
        (deref y))]
    [(N) 0]))

(define (move
  [_a : (& (arena.Arena x))]
  [b : (&mut x (H x))]
  [z : (in x (&mut x i64))]) : i64
  (match b.e
    [(Y p)
      (let
        [y z]
        (set! y p)
        (set! (deref y) 3)
        (deref y))]
    [(N) 0]))

(define (main) : i64
  42)