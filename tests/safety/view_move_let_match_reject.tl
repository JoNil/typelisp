;; #12716: a pattern's view of a part that holds a reference is not owned:
;; a part of a `let` view.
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

(define (go [_a : (& (arena.Arena x))] [b : (&mut x (H x))] [_g : (& x i64)]) : i64
  (match b.e
    [(Y _)
      (let
        [u b.e]
        (match u
          [(Y p)
            (let
              [_t (box p)]
              1)]
          [(N) 0]))]
    [(N) 0]))

(define (main) : i64
  0)