(import stdlib.arena)

(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defenum TaggedRes
  (:lifetimes b)
  (Ok i64)
  (Err (-> (in b (Box V)) i64)))

(defenum PlainRes
  (Ok i64)
  (Err (-> (Box V) i64)))

(define (launder-try [_o : (& r (arena.Arena b))] [res : (TaggedRes b)]) : PlainRes
  (let
    [n : i64 (try res)]
    (PlainRes.Ok n)))

(define (main) : i64
  (let
    [a2 (arena.make-atomic)]
    [f
      (lambda ([_x : (in a2 (Box V))]) : i64
        7)]
    (match (launder-try (& a2) (TaggedRes.Err f))
      [(PlainRes.Ok n) n]
      [(PlainRes.Err g) (g (box (V.A (S (box 7) 1))))])))