;; #12805: an access of a box in an arena also accesses what its contents refer
;; to. Each function writes 99 through a `&mut` the box holds, while a borrow
;; made through that `&mut` is in use.
(import stdlib.arena)

(defstruct I
  (b (Box i64))
  (n i64))

(defstruct W
  (:lifetimes p)
  (m (&mut p I))
  (n i64))

(defstruct S
  (:lifetimes p)
  (b (Box (&mut p I)))
  (n i64))

(define g-owner
  (arena.make-atomic))

(define (make) : I
  (I (box 7) 7))

(define (spoil [w : (Box (&mut x I))]) : i64
  (set! (deref (deref w)).n 99)
  0)

(define (spoil-held [w : (Box (W x))]) : i64
  (set! (deref (deref w).m).n 99)
  0)

(define (spoil-nested [w : (Box (S x))]) : i64
  (set! (deref (deref (deref w).b)).n 99)
  0)

(define (put! [r : (&mut (&mut x I))]) : i64
  (set! (deref (deref r)).n 99)
  0)

(define (read [z : (& i64)] [n : i64]) : i64
  (+ (deref z) n))

(define (argument) : i64
  (let
    [q (make)]
    [h (in-arena g-owner (box (&mut q)))]
    [z (& (deref (deref h)).n)]
    (spoil h)
    (deref z)))

(define (later-argument) : i64
  (let
    [q (make)]
    [h (in-arena g-owner (box (&mut q)))]
    (read (& (deref (deref h)).n) (spoil h))))

(define (new-name) : i64
  (let
    [q (make)]
    [h (in-arena g-owner (box (&mut q)))]
    [z (& (deref (deref h)).n)]
    [m h]
    (set! (deref (deref m)).n 99)
    (deref z)))

;; Both names could write the same storage.
(define (two-writers) : i64
  (let
    [q (make)]
    [h (in-arena g-owner (box (&mut q)))]
    [z (&mut (deref (deref h)).n)]
    [m h]
    (set! (deref z) 99)
    (deref (deref m)).n))

(define (capture) : i64
  (let
    [q (make)]
    [h (in-arena g-owner (box (&mut q)))]
    [z (& (deref (deref h)).n)]
    [f
      (lambda () : i64
        (spoil h))]
    (+ (f) (deref z))))

(define (one-arm [n : i64]) : i64
  (let
    [q (make)]
    [h (in-arena g-owner (box (&mut q)))]
    [z (& (deref (deref h)).n)]
    (+
      (if (= n 0)
        (spoil h)
        0)
      (deref z))))

;; The move stands before the borrow in the text and after it in the loop.
(define (move-in-loop
  [_a : (& (arena.Arena x))]
  [h : (in x (Box (&mut x I)))]
  [o : (& x i64)]) : i64
  (let
    [z : (& x i64) o]
    [i : i64 0]
    (while (< i 2)
      (when (= i 1) (return (+ (spoil h) (read z 0))))
      (set! z (& (deref (deref h)).n))
      (set! i (+ i 1)))
    0))

(define (lend) : i64
  (let
    [q (make)]
    [h (in-arena g-owner (box (&mut q)))]
    [z (& (deref (deref h)).n)]
    (put! (&mut (deref h)))
    (deref z)))

(define (held-in-a-struct) : i64
  (let
    [q (make)]
    [h (in-arena g-owner (box (W (&mut q) 0)))]
    [z (& (deref (deref h).m).n)]
    (spoil-held h)
    (deref z)))

(define (nested-boxes) : i64
  (let
    [q (make)]
    [h (in-arena g-owner (box (S (box (&mut q)) 0)))]
    [z (& (deref (deref (deref h).b)).n)]
    (spoil-nested h)
    (deref z)))

(define (put-i! [p : (&mut I)] [_n : i64]) : i64
  (set! (deref p).n 99)
  0)

(define (later-argument-replaces-box
  [a : (& (arena.Arena x))]
  [p : (&mut x I)]
  [q : (&mut x I)]) : i64
  (let
    [h (in-arena a (box p))]
    [z (& (deref (deref h)).n)]
    (put-i!
      (&mut (deref (deref h)))
      (begin
        (set! h (in-arena a (box q)))
        0))
    (deref z)))

(define (main) : i64
  (argument))