;; The second call reads through `z`, which holds a reborrow of `h` by then, and
;; writes `h` under that borrow (#12952): a segfault when it was accepted.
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
  (r (&mut p V))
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
            (match (& (deref z.r))
              [(A s)
                (let
                  [q (& s.n)]
                  (begin
                    (set! (deref h) (V.B 1234567 1))
                    (deref (deref q))))]
              [(B n _) n])]
          (begin
            (set! (deref h) (V.A (S (box 7))))
            (set! z.r (&mut (deref h)))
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
    [z (Z (plain d o) 1)]
    (go o (handle c o) (&mut z))))

(define (main) : i64
  (let
    [a (arena.make)]
    (run (& a))))