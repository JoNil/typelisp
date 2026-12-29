(import stdlib.arena)

(defstruct I
  (n i64))

(define g
  (arena.make-atomic))

(define (bump [p : (&mut I)]) : unit
  (set! (deref p).n 8))

(define (main) : i64
  (let
    [h (in-arena g (box (I 7)))]
    [r (&mut (deref h))]
    (set! h (in-arena g (box (I 1))))
    (let
      [m h]
      (bump r)
      (- (+ (deref r).n (deref m).n) 9))))