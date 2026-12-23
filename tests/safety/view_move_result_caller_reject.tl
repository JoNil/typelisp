;; #12716: a pattern's view of a part that holds a reference is not owned:
;; given to a caller, who would box it and write its owner.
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
  (e (O p)))

(defenum O
  (:lifetimes p)
  (W (E p)))

(define (f [_a : (& (arena.Arena x))] [b : (&mut x (H x))]) : (in x (E x))
  (match b.e
    [(W i) i]))

(define (go [a : (& (arena.Arena x))] [b : (&mut x (H x))]) : i64
  (match (f a b)
    [(Y p)
      (let
        [t (box p)]
        (match b.e
          [(W (Y q)) (set! (deref q.e) 9)]
          [(W (N)) unit])
        (deref (deref t).e))]
    [(N) 0]))

(define (main) : i64
  0)