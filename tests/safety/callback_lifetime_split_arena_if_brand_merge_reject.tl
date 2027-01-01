(import stdlib.arena)
(import stdlib.io)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (f-a1-a2
  [_x : (& r1 (arena.Arena b1))]
  [_y : (& r2 (arena.Arena b2))]
  [_v : (in b1 (Box V))]) : (in b2 (Box V))
  (io.panic "unreachable"))

(define (f-a2-a2
  [_x : (& r1 (arena.Arena b1))]
  [_y : (& r2 (arena.Arena b2))]
  [v : (in b2 (Box V))]) : (in b2 (Box V))
  v)

(define (make-f1 [_x : (& r1 (arena.Arena b1))] [_y : (& r2 (arena.Arena b2))]) : (->
    (& r1 (arena.Arena b1))
    (& r2 (arena.Arena b2))
    (in b1 (Box V))
    (in b2 (Box V)))
  f-a1-a2)

(define (make-f2 [_x : (& r1 (arena.Arena b1))] [_y : (& r2 (arena.Arena b2))]) : (->
    (& r1 (arena.Arena b1))
    (& r2 (arena.Arena b2))
    (in b2 (Box V))
    (in b2 (Box V)))
  f-a2-a2)

(define (main) : i64
  (let
    [a1 (arena.make)]
    [a2 (arena.make-atomic)]
    [f1 (make-f1 (& a1) (& a2))]
    [f2 (make-f2 (& a1) (& a2))]
    [_
      (if false
        f1
        f2)]
    0))