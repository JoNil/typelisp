(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (n i64))

(define g
  (arena.make-atomic))

(define (make [n : i64]) : I
  (I (K (box n) n) n))

(define (fr [a : (& (arena.Arena x))] [n : i64]) : (in x (Box I))
  (in-arena a (box (make n))))

(define (f [_a : (& (arena.Arena x))] [h : (in x (Box I))] [o : (in x (Box I))]) : i64
  (let
    [m o]
    (set!
      (deref h)
      (begin
        (set! m h)
        (make 99)))
    (deref m).n))

(define (main) : i64
  (f (& g) (fr (& g) 7) (fr (& g) 7)))