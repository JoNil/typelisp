(import stdlib.arena)

(defstruct S
  (n (Box i64)))

(defenum V
  (A S)
  (B i64 i64))

(defstruct C
  (v (Array V 2))
  (n i64))

(define (ar) : (Array V 2)
  (array (V.A (S (box 7))) (V.A (S (box 7)))))

(define (plain [c : (in p (Box C))] [_o : (& (arena.Arena p))]) : (&mut
    p
    (Array V 2))
  (&mut (deref c).v))

(define (go
  [_o : (& (arena.Arena p))]
  [m : (&mut p (Array V 2))]
  [c : (&mut p (Array V 2))]) : i64
  (let
    [t (tuple m 1)]
    (match (& (array-ref (deref (tuple-ref t 0)) 1))
      [(A s)
        (let
          [q (& s.n)]
          (begin
            (set!
              (array-ref
                (deref (tuple-ref t 0))
                (begin
                  (set! (tuple-ref t 0) c)
                  1))
              (V.B 1234567 1))
            (deref (deref q))))]
      [(B n _) n])))

(define (run [o : (& (arena.Arena p))]) : i64
  (let
    [d (in-arena o (box (C (ar) 1)))]
    [e (in-arena o (box (C (ar) 1)))]
    (go o (plain d o) (plain e o))))

(define (main) : i64
  (let
    [a (arena.make)]
    (run (& a))))