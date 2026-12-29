(import stdlib.arena)

(defstruct I
  (n i64))

(define g
  (arena.make-atomic))

(define (fm [a : (& (arena.Arena x))]) : (&mut x I)
  (let
    [b (in-arena a (box (I 7)))]
    (&mut (deref b))))

(define (go [a : (& (arena.Arena x))]) : i64
  (let
    [p (fm a)]
    [z (& (deref p).n)]
    (set!
      (deref p)
      (begin
        (set! p (fm a))
        (I 99)))
    (deref z)))

(define (main) : i64
  (go (& g)))