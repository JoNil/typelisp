(import stdlib.arena)

(defstruct V
  (x i64)
  (y i64))

(define (run [a : (& (arena.Arena r))] [i : i64]) : i64
  (let
    [v : (Array (Tuple (in r (Box V)) (Box i64)) 2)
      (array
        (tuple (in-arena a (box (V 1 2))) (box 10))
        (tuple (in-arena a (box (V 3 4))) (box 20)))]
    (set!
      (deref (tuple-ref (array-ref v i) 0)).x
      (begin
        (set! (array-ref v 0) (tuple (in-arena a (box (V 5 6))) (box 30)))
        9))
    (deref (tuple-ref (array-ref v 0) 0)).x))

(define (main) : i64
  (with ([a (arena.create-safe 4096) arena.destroy-safe!]) (run (& a) 0)))