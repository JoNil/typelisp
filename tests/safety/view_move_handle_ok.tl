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
  [c : bool]) : unit
  (match b.e
    [(Y p)
      (let
        [y
          (if c
            z
            p)]
        (set! (deref y) 9))]
    [(N) unit]))

(define (move [_a : (& (arena.Arena x))] [b : (&mut x (H x))]) : unit
  (match b.e
    [(Y p)
      (let
        [y (box p)]
        (set! (deref (deref y)) 9))]
    [(N) unit]))

(define (main) : i64
  42)