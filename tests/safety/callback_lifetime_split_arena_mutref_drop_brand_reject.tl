(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(define (ret-a1 [x : (& r1 (arena.Arena b1))]) : (in b1 (Box V))
  (in-arena x (box (V.A (S (box 7) 1)))))

(define (make-f [_x : (& r1 (arena.Arena b1))]) : (->
    (& r1 (arena.Arena b1))
    (in b1 (Box V)))
  ret-a1)

(define (take-mut-untagged
  [_m : (&mut f (-> (& r1 (arena.Arena b1)) (Box V)))]
  [_x : (& r1 (arena.Arena b1))]) : i64
  0)

(define (main) : i64
  (let
    [a1 (arena.make)]
    [f (make-f (& a1))]
    (take-mut-untagged (&mut f) (& a1))))