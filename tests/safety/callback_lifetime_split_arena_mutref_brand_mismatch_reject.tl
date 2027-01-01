(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (id-a2
  [_x : (& r1 (arena.Arena b1))]
  [_y : (& r2 (arena.Arena b2))]
  [v : (in b2 (Box V))]) : (in b2 (Box V))
  v)

(define (make-f2 [_x : (& r1 (arena.Arena b1))] [_y : (& r2 (arena.Arena b2))]) : (->
    (& r1 (arena.Arena b1))
    (& r2 (arena.Arena b2))
    (in b2 (Box V))
    (in b2 (Box V)))
  id-a2)

(define (take-mut
  [_m
    : (&mut
      f
      (->
        (& r1 (arena.Arena b1))
        (& r2 (arena.Arena b2))
        (in b1 (Box V))
        (in b2 (Box V))))]
  [_x : (& r1 (arena.Arena b1))]
  [_y : (& r2 (arena.Arena b2))]) : i64
  0)

(define (main) : i64
  (let
    [a1 (arena.make)]
    [a2 (arena.make-atomic)]
    [f2 (make-f2 (& a1) (& a2))]
    (take-mut (&mut f2) (& a1) (& a2))))