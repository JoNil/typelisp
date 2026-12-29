;; #12657: diverging call/store operands after borrowing a reference variable
;; must still define deferred pin loans for `--verify-ir`.
(defstruct M
  (a i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(define (mg) : G
  (G (M 1 (box 1)) (M 2 (box 2))))

(define (take [m : (&mut M)] [x : i64]) : i64
  (+ m.a x))

(define (diverge-plain) : i64
  (let
    [g (mg)]
    [r (&mut g.m)]
    (take (&mut r) (return 7))))

(define (diverge-joined [c : bool]) : i64
  (let
    [g (mg)]
    [r
      (if c
        (&mut g.m)
        (&mut g.o))]
    (take (&mut r) (return 11))))

(define (diverge-store-box) : i64
  (let
    [b (box (array 1 2))]
    [r (&mut (deref b))]
    (set! (array-ref (&mut r) 0) (return 13))
    0))

(define (diverge-store-select [c : bool]) : i64
  (let
    [a (array 1 2)]
    [b (array 3 4)]
    [r1 (&mut a)]
    [r2 (&mut b)]
    (set!
      (array-ref
        (if c
          (&mut r1)
          (&mut r2))
        0)
      (return 11))
    0))

(define (main) : i64
  (+
    (diverge-plain)
    (diverge-joined true)
    (diverge-store-box)
    (diverge-store-select true)))