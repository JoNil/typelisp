;; A call writes the element while the variant matched from it is borrowed.
(import stdlib.arena)

(defstruct S
  (n (Box i64)))

(defenum V
  (A S)
  (B i64 i64))

(define (other) : V
  (V.B 4096 1))

(define (boxed) : V
  (V.A (S (box 7))))

(define (put [v : (&mut V)]) : unit
  (set! (deref v) (other)))

(define (go [o : (& (arena.Arena p))]) : i64
  (let
    [b (in-arena o (box (array (boxed) (boxed))))]
    [c (in-arena o (box (array (boxed) (boxed))))]
    (let
      [r (& (deref b))]
      (match (& (array-ref (deref r) 1))
        [(A s)
          (begin
            (put
              (&mut
                (array-ref
                  (deref b)
                  (begin
                    (set! b c)
                    1))))
            (deref s.n))]
        [(B q _) q]))))

(define (main) : i64
  (let
    [o (arena.make)]
    (go (& o))))