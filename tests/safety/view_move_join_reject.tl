;; #12716: a pattern's view of a part that holds a reference is not owned:
;; the result of an `if` with an owned value.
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
  (match b.e
    [(Y p)
      (let
        [_t
          (if (= 1 1)
            p
            (in-arena a (K g (box 3))))]
        1)]
    [(N) 0]))

(define (main) : i64
  0)