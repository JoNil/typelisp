;; The index reads an element of the arena box its borrow goes through.
(import stdlib.arena)

(define (go [o : (& (arena.Arena p))]) : i64
  (let
    [b (in-arena o (box (array (cast 5 : i64) (cast 6 : i64))))]
    (let
      [x (&mut (array-ref (deref b) (- (array-ref (deref b) 0) 4)))]
      (set! (deref x) 42)
      (array-ref (deref b) 1))))

(define (main) : i64
  (let
    [o (arena.make)]
    (go (& o))))