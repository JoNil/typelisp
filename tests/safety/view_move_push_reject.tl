;; #12716: a pattern's view of a part that holds a reference is not owned:
;; pushed on a dynamic array.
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
        [t : (__tl_dyn-array (K x))
          (__tl_make-array (in-arena a (K g (box 3))))]
        (__tl_array-push! t p)
        1)]
    [(N) 0]))

(define (main) : i64
  0)