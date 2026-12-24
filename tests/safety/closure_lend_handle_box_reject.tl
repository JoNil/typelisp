;; As `closure_lend_handle_call_reject`, the handle stored in a box.
(import stdlib.arena)

(defstruct S
  (n (Box i64)))

(defenum V
  (A S)
  (B i64 i64))

(defstruct C
  (v V)
  (n i64))

(defstruct Z
  (:lifetimes p)
  (r (Box (&mut p V)))
  (n i64))

(define (handle [c : (in p (Box C))] [_o : (& (arena.Arena p))]) : (in
    p
    (&mut p V))
  (&mut (deref c).v))

(define (go
  [_o : (& (arena.Arena p))]
  [h : (in p (&mut p V))]
  [z : (&mut q (Z p))]) : i64
  (let
    [w
      (lambda () : i64
        (let
          [r
            (match (& (deref (deref z.r)))
              [(A s)
                (let
                  [q (& s.n)]
                  (begin
                    (set! (deref h) (V.B 1234567 1))
                    (deref (deref q))))]
              [(B n _) n])]
          (begin
            (set! (deref h) (V.A (S (box 7))))
            (set! z.r (box h))
            r)))]
    (begin
      (w)
      (w))))

(define (plain [c : (in p (Box C))] [_o : (& (arena.Arena p))]) : (&mut p V)
  (&mut (deref c).v))

(define (run [o : (& (arena.Arena p))]) : i64
  (let
    [c (in-arena o (box (C (V.A (S (box 7))) 1)))]
    [d (in-arena o (box (C (V.A (S (box 7))) 1)))]
    [z (Z (box (plain d o)) 1)]
    (go o (handle c o) (&mut z))))

(define (main) : i64
  (let
    [a (arena.make)]
    (run (& a))))