;; #12805: an access of a box in an arena is an access of its contents, and the
;; other way round. Each function writes 99 (or another variant) to storage that
;; is still borrowed or already taken.
(import stdlib.arena)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (n i64))

(defenum V
  (A K)
  (B i64 i64))

(defstruct Pair
  (:lifetimes p)
  (z (& p i64))
  (h (Box I)))

(defstruct Token
  (:cleanup cleanup-token)
  (digit i64 (:cleanup drop-digit)))

(define g-owner
  (arena.make-atomic))

(define (drop-digit [_digit : i64]) : unit
  unit)

(define (make) : I
  (I (K (box 7) 7) 7))

(define (read [z : (& i64)]) : i64
  (deref z))

(define (put! [h : (&mut (Box I))]) : unit
  (set! (deref (deref h)).n 99))

(define (move) : i64
  (let
    [h (in-arena g-owner (box (make)))]
    [z (& (deref h).k)]
    [m h]
    (set! (deref m).k.n 99)
    z.n))

(define (lend) : i64
  (let
    [h (in-arena g-owner (box (make)))]
    [z (& (deref h).n)]
    (put! (&mut h))
    (deref z)))

(define (store-whole) : i64
  (let
    [h (in-arena g-owner (box (V.A (K (box 7) 7))))]
    (match (& (deref h))
      [(A k)
        (begin
          (set! (deref h) (V.B 1234567 1))
          (deref k.b))]
      [(B _ _) 90])))

(define (store-part) : i64
  (let
    [h (in-arena g-owner (box (make)))]
    [z (& h)]
    (set! (deref h).n 99)
    (deref (deref z)).n))

;; The move stands before the borrow in the text and after it in the loop.
(define (move-in-loop
  [_a : (& (arena.Arena x))]
  [h : (in x (Box I))]
  [o : (in x (Box I))]) : i64
  (let
    [z : (& x i64) (& (deref o).n)]
    [i : i64 0]
    (while (< i 2)
      (when
        (= i 1)
        (let
          [m h]
          (set! (deref m).n 99)
          (return (read z))))
      (set! z (& (deref h).n))
      (set! i (+ i 1)))
    0))

(define (tuple-part) : i64
  (let
    [t (in-arena g-owner (tuple (box (make)) 1))]
    [z (& (deref (tuple-ref t 0)).n)]
    [m t]
    (set! (deref (tuple-ref m 0)).n 99)
    (deref z)))

(define (beside-its-box) : i64
  (let
    [h (in-arena g-owner (box (make)))]
    [p (in-arena g-owner (Pair (& (deref h).n) h))]
    (set! (deref p.h).n 99)
    (deref p.z)))

(define (to-a-thread) : i64
  (let
    [h (in-arena g-owner (box (make)))]
    [z (& (deref h).n)]
    (match (ti.spawn
      (lambda () : i64
        (deref h).n))
      [(ti.I64SpawnErr _) 1]
      [(ti.I64SpawnOk w)
        (match (ti.join w)
          [(ti.I64JoinOk n) (+ n (deref z))]
          [_ 2])])))

(define (cleanup-under-a-borrow) : i64
  (let
    [h (in-arena g-owner (box (Token 7)))]
    [z (& (deref h).digit)]
    [m h]
    [t (deref m)]
    (cleanup-token t)
    (deref z)))

;; Taking a part empties every box around it.
(define (nested-part) : i64
  (let
    [h (in-arena g-owner (box (box (make))))]
    [k (deref (deref h)).k]
    [m h]
    (set! (deref (deref (deref m)).k.b) 99)
    (deref k.b)))

(define (nested-match) : i64
  (let
    [h (in-arena g-owner (box (box (make))))]
    (match (deref (deref h))
      [(I k _)
        (let
          [m h]
          (set! (deref (deref (deref m)).k.b) 99)
          (deref k.b))])))

;; A new box in the name frees the borrow only where it is stored: not in the
;; first round here (`box-stored-again` stores one in each).
(define (stored-on-one-path) : i64
  (let
    [h (in-arena g-owner (box (make)))]
    [i : i64 0]
    [sum : i64 0]
    (while (< i 2)
      (let
        [z (& (deref h).n)]
        (when (= i 1) (set! h (in-arena g-owner (box (make)))))
        (let
          [m h]
          (set! (deref m).n 99)
          (set! h (in-arena g-owner (box (make)))))
        (set! sum (+ sum (deref z))))
      (set! i (+ i 1)))
    sum))

;; The value moves the box away: a store into its contents doesn't bring it back.
(define (moved-in-the-value) : i64
  (let
    [h (in-arena g-owner (box (make)))]
    [o (in-arena g-owner (box (make)))]
    (set!
      (deref h).n
      (begin
        (set! o h)
        1))
    (let
      [z (& (deref o).k.n)]
      (set! (deref h).k.n 99)
      (deref z))))

(define (moved-in-the-whole-value
  [_a : (& (arena.Arena x))]
  [h0 : (in x (Box I))]
  [o0 : (in x (Box I))]) : i64
  (let
    [h h0]
    [o o0]
    (set!
      (deref h)
      (begin
        (set! o h)
        (make)))
    (let
      [z (& (deref o).k.n)]
      (set! (deref h).k.n 99)
      (deref z))))

(define (bump! [p : (&mut I)]) : unit
  (set! (deref p).n 8))

;; Writing through an earlier loan of replaced contents does not re-initialize
;; the moved box name.
(define (moved-name-back-through-ref) : i64
  (let
    [h (in-arena g-owner (box (make)))]
    [r (&mut (deref h))]
    (set! h (in-arena g-owner (box (make))))
    (let
      [m h]
      [z (& (deref m).n)]
      (bump! r)
      (set! (deref h).n 99)
      (deref z))))

(define (main) : i64
  (move))