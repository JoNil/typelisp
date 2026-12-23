;; #12806, #12805: loops that move a `&mut` or a box in an arena in each round
;; and stay valid. Above all a name stored again while the old reference is
;; still used: what is moved after that is the new one. Exit 42.
(import stdlib.arena)

(defstruct I
  (b (Box i64))
  (n i64))

(defstruct W
  (:lifetimes p)
  (m (&mut p I))
  (n i64))

(define (make [n : i64]) : I
  (I (box n) n))

(define (add! [h : (&mut x I)]) : unit
  (set! (deref h).n (+ (deref h).n 1)))

;; 1 + 2: each round reads the reference stored in the round before.
(define (stored-again [h0 : (&mut x I)] [h1 : (&mut x I)] [h2 : (&mut x I)]) : i64
  (let
    [h h0]
    [sum : i64 0]
    (for [next (array h1 h2)]
      (let
        [z (& (deref h).n)]
        (set! h next)
        (let
          [m h]
          (set! (deref m).n (+ (deref m).n 1))
          (set! h m))
        (set! sum (+ sum (deref z)))))
    sum))

;; 1 + 1 + 1
(define (box-stored-again [a : (& (arena.Arena x))]) : i64
  (let
    [h (in-arena a (box (make 1)))]
    [i : i64 0]
    [sum : i64 0]
    (while (< i 3)
      (let
        [z (& (deref h).n)]
        (set! h (in-arena a (box (make 1))))
        (let
          [m h]
          (set! (deref m).n 99)
          (set! h (in-arena a (box (make 1)))))
        (set! sum (+ sum (deref z))))
      (set! i (+ i 1)))
    sum))

;; 3 + 4 + 5
(define (moved-and-back [h0 : (&mut x I)]) : i64
  (let
    [h h0]
    [i : i64 0]
    [sum : i64 0]
    (while (< i 3)
      (let
        [z (& (deref h).n)]
        (set! sum (+ sum (deref z))))
      (let
        [m h]
        (add! m)
        (set! h m))
      (set! i (+ i 1)))
    sum))

;; 7 + 8 + 9
(define (holder-moved-and-back [w0 : (&mut x (W x))]) : i64
  (let
    [w w0]
    [i : i64 0]
    [sum : i64 0]
    (while (< i 3)
      (let
        [z (& (deref (deref w).m).n)]
        (set! sum (+ sum (deref z))))
      (let
        [u w]
        (add! (&mut (deref (deref u).m)))
        (set! w u))
      (set! i (+ i 1)))
    sum))

(define (main) : i64
  (let
    [a (arena.make)]
    [c1 (make 1)]
    [c2 (make 1)]
    [c3 (make 5)]
    [c4 (make 3)]
    [c5 (in-arena (& a) (make 7))]
    [w (in-arena (& a) (W (&mut c5) 0))]
    (+
      (stored-again (&mut c1) (&mut c2) (&mut c3))
      (box-stored-again (& a))
      (moved-and-back (&mut c4))
      (holder-moved-and-back (&mut w)))))