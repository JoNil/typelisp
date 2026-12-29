(import stdlib.arena)

(defstruct I
  (n i64))

(define g
  (arena.make-atomic))

(define (f
  [a : (& (arena.Arena x))]
  [h0 : (in x (Box I))]
  [o0 : (in x (Box I))]) : i64
  (let
    [h h0]
    [o o0]
    [z : (& x i64) (& (deref o).n)]
    (set!
      (deref h).n
      (begin
        (set! o (replace! h (in-arena a (box (I 1)))))
        (set! z (& (deref o).n))
        99))
    (- (deref z) 7)))

(define (main) : i64
  (f (& g) (in-arena g (box (I 7))) (in-arena g (box (I 3)))))