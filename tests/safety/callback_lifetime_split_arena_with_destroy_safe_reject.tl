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

(define (launder
  [f
    : (->
      (& r1 (arena.Arena b1))
      (& r2 (arena.Arena b2))
      (in b1 (Box V))
      (in b2 (Box V)))]
  [x : (& r1 (arena.Arena b1))]
  [y : (& r2 (arena.Arena b2))]
  [v : (in b1 (Box V))]) : (in b2 (Box V))
  (f x y v))

(define (main) : i64
  (with
    ([a1 (arena.make) arena.destroy-safe!])
    (let
      [a2 (arena.make-atomic)]
      [f2 (make-f2 (& a1) (& a2))]
      [b1 (in-arena a1 (box (V.A (S (box 7) 1))))]
      [b2 (launder f2 (& a1) (& a2) b1)]
      (match (deref b2)
        [(A s) (deref s.n)]
        [_ 0]))))