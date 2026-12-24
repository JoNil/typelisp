;; The index swaps two arena boxes; `x` would name the element `c` holds.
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

(define (go [o : (& (arena.Arena p))]) : i64
  (let
    [b (in-arena o (box (array (boxed) (boxed))))]
    [c (in-arena o (box (array (boxed) (boxed))))]
    (let
      [x
        (&mut
          (array-ref
            (deref b)
            (let
              [k b]
              (set! b c)
              (set! c k)
              1)))]
      (match (& (array-ref (deref c) 1))
        [(A s)
          (begin
            (set! (deref x) (other))
            (deref s.n))]
        [(B q _) q]))))

(define (main) : i64
  (let
    [o (arena.make)]
    (go (& o))))