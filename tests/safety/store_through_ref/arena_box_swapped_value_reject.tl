(import stdlib.arena)

(defstruct S
  (n (Box i64)))

(defenum V
  (A S)
  (B i64 i64))

(define g
  (arena.make-atomic))

(define (new) : V
  (V.B 4096 1))

(define (sv) : V
  (V.A (S (box 7))))

(define (main) : i64
  (let
    [h (in-arena g (box (sv)))]
    [o (in-arena g (box (sv)))]
    (set!
      (deref h)
      (begin
        (set! o h)
        (set! h (in-arena g (box (sv))))
        (new)))
    (match (& (deref o))
      [(A s) (deref s.n)]
      [(B q _) 90])))