;; #12806: a `&mut`, or what holds one, is moved, lent or replaced before the
;; text borrows through it, and a loop brings the borrow round. Each function
;; writes 99 through the new name while `z` still borrows it.
(import stdlib.iterator)

(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (n i64))

(defstruct W
  (:lifetimes p)
  (m (&mut p I))
  (n i64))

(define (read [z : (& K)]) : i64
  z.n)

(define (end [_m : (&mut x I)]) : unit
  unit)

(define (put! [w : (&mut (W x))]) : unit
  (set! (deref (deref w).m).k.n 99))

(define (by-let [h0 : (&mut x I)] [o : (& x I)]) : i64
  (let
    [h h0]
    [z : (& x K) (& (deref o).k)]
    [i : i64 0]
    (while (< i 2)
      (when
        (= i 1)
        (let
          [m h]
          (set! (deref m).k.n 99)
          (return (read z))))
      (set! z (& (deref h).k))
      (set! i (+ i 1)))
    0))

(define (by-match [h0 : (&mut x I)] [o : (& x I)]) : i64
  (let
    [h h0]
    [z : (& x K) (& (deref o).k)]
    (for [i (iterator.range 0 2)]
      (when
        (= i 1)
        (match h
          [m
            (begin
              (set! (deref m).k.n 99)
              (return (read z)))]))
      (set! z (& (deref h).k)))
    0))

(define (by-with [h0 : (&mut x I)] [o : (& x I)]) : i64
  (let
    [h h0]
    [z : (& x K) (& (deref o).k)]
    [i : i64 0]
    (while (< i 2)
      (when
        (= i 1)
        (with ([m h end]) (set! (deref m).k.n 99))
        (return (read z)))
      (set! z (& (deref h).k))
      (set! i (+ i 1)))
    0))

(define (by-tuple [h0 : (&mut x I)] [o : (& x I)]) : i64
  (let
    [h h0]
    [z : (& x K) (& (deref o).k)]
    (for [i (iterator.range 0 2)]
      (when
        (= i 1)
        (let
          [m (tuple h 1)]
          (set! (deref (tuple-ref m 0)).k.n 99)
          (return (read z))))
      (set! z (& (deref h).k)))
    0))

(define (by-capture [h0 : (&mut x I)] [o : (& x I)]) : i64
  (let
    [h h0]
    [z : (& x K) (& (deref o).k)]
    [i : i64 0]
    (while (< i 3)
      (when
        (= i 1)
        ((lambda ([n : i64]) : unit
            (set! (deref h).k.n n))
          99)
        (return (read z)))
      (when (= i 0) (set! z (& (deref h).k)) (set! i 1) (continue))
      (set! i (+ i 1)))
    0))

(define (by-argument [w0 : (&mut x (W x))] [o : (& x I)]) : i64
  (let
    [w w0]
    [z : (& x K) (& (deref o).k)]
    [i : i64 0]
    (while (< i 2)
      (when (= i 1) (put! w) (return (read z)))
      (set! z (& (deref (deref w).m).k))
      (set! i (+ i 1)))
    0))

(define (by-replace [w0 : (&mut x (W x))] [h1 : (&mut x I)] [o : (& x I)]) : i64
  (let
    [w w0]
    [z : (& x K) (& (deref o).k)]
    [i : i64 0]
    (while (< i 2)
      (when
        (= i 1)
        (let
          [m (replace! (deref w).m h1)]
          (set! (deref m).k.n 99)
          (return (read z))))
      (set! z (& (deref (deref w).m).k))
      (set! i (+ i 1)))
    0))

(define (main) : i64
  0)