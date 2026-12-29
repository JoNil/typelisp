(import stdlib.arena)

(defstruct S
  (n (Box i64)))

(defenum V
  (A S)
  (B i64 i64))

(define (new) : V
  (V.B 4096 1))

(define (sv) : V
  (V.A (S (box 7))))

(define (go [o : (& (arena.Arena p))]) : i64
  (let
    [b (in-arena o (box (array (sv) (sv))))]
    [c (in-arena o (box (array (sv) (sv))))]
    (let
      [r (& (deref b))]
      (match (& (array-ref (deref r) 1))
        [(A s)
          (begin
            (set!
              (array-ref
                (deref b)
                (begin
                  (set! b c)
                  1))
              (new))
            (deref s.n))]
        [(B q _) q]))))

(define (main) : i64
  (let
    [o (arena.make)]
    (go (& o))))