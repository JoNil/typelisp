;; #12805: a place formed before its index, its value or a later argument runs
;; may go through the box these replace. A new box stored there leaves a borrow
;; of the old contents alone only when no such place waits (#12891, #12917).
;; Each function writes 99 to old contents that are still borrowed.
(import stdlib.arena)

(defstruct I
  (b (Box i64))
  (n i64))

(define (make [n : i64]) : I
  (I (box n) n))

(define (fresh [a : (& (arena.Arena x))]) : (in x (Box (Array I 2)))
  (in-arena a (box (array (make 1) (make 1)))))

(define (put! [p : (&mut I)] [_n : i64]) : i64
  (set! (deref p).n 99)
  0)

(define (same [n : i64]) : i64
  n)

(define (set-index
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box (Array I 2)))]
  [c : (in x (Box (Array I 2)))]) : i64
  (let
    [b b0]
    [z (& (array-ref (deref b) 1).n)]
    (set!
      (array-ref
        (deref b)
        (begin
          (set! b c)
          1))
      (make 99))
    (deref z)))

(define (set-array-value
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box (Array I 2)))]
  [c : (in x (Box (Array I 2)))]) : i64
  (let
    [b b0]
    [z (& (array-ref (deref b) 1).n)]
    (set!
      (array-ref (deref b) 1)
      (begin
        (set! b c)
        (make 99)))
    (deref z)))

(define (set-value
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box I))]
  [c : (in x (Box I))]) : i64
  (let
    [b b0]
    [z (& (deref b).n)]
    (set!
      (deref b)
      (begin
        (set! b c)
        (make 99)))
    (deref z)))

(define (set-part
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box I))]
  [c : (in x (Box I))]) : i64
  (let
    [b b0]
    [z (& (deref b).n)]
    (set!
      (deref b).n
      (begin
        (set! b c)
        99))
    (deref z)))

(define (replace-index
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box (Array I 2)))]
  [c : (in x (Box (Array I 2)))]) : i64
  (let
    [b b0]
    [z (& (array-ref (deref b) 1).n)]
    (replace!
      (array-ref
        (deref b)
        (begin
          (set! b c)
          1))
      (make 99))
    (deref z)))

(define (replace-value
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box I))]
  [c : (in x (Box I))]) : i64
  (let
    [b b0]
    [z (& (deref b).n)]
    (replace!
      (deref b)
      (begin
        (set! b c)
        (make 99)))
    (deref z)))

(define (borrow-index
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box (Array I 2)))]
  [c : (in x (Box (Array I 2)))]) : i64
  (let
    [b b0]
    [z (& (array-ref (deref b) 1).n)]
    [p
      (&mut
        (array-ref
          (deref b)
          (begin
            (set! b c)
            1)))]
    (set! (deref p).n 99)
    (deref z)))

(define (argument-index
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box (Array I 2)))]
  [c : (in x (Box (Array I 2)))]) : i64
  (let
    [b b0]
    [z (& (array-ref (deref b) 1).n)]
    (put!
      (&mut
        (array-ref
          (deref b)
          (begin
            (set! b c)
            1)))
      0)
    (deref z)))

(define (later-argument
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box I))]
  [c : (in x (Box I))]) : i64
  (let
    [b b0]
    [z (& (deref b).n)]
    (put!
      (&mut (deref b))
      (begin
        (set! b c)
        0))
    (deref z)))

(define (nested-operand
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box I))]
  [c : (in x (Box I))]) : i64
  (let
    [b b0]
    [z (& (deref b).n)]
    (put!
      (&mut (deref b))
      (same
        (let
          [n : i64 0]
          (set! b c)
          n)))
    (deref z)))

(define (loop-in-index
  [a : (& (arena.Arena x))]
  [b0 : (in x (Box (Array I 2)))]) : i64
  (let
    [b b0]
    [z (& (array-ref (deref b) 1).n)]
    (set!
      (array-ref
        (deref b)
        (let
          [i 0]
          (set! b (fresh a))
          (while (< i 1)
            (set! b (fresh a))
            (set! i (+ i 1)))
          i))
      (make 99))
    (deref z)))

;; The array was taken out before the new box came: the place still goes there.
(define (index-after-a-part-was-taken
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box (Tuple (Array I 2) i64)))]
  [c : (in x (Box (Tuple (Array I 2) i64)))]) : i64
  (let
    [b b0]
    [taken (tuple-ref (deref b) 0)]
    (set!
      (deref
        (array-ref
          (tuple-ref (deref b) 0)
          (begin
            (set! b c)
            1)).b)
      99)
    (deref (array-ref taken 1).b)))

(define (second-box
  [_a : (& (arena.Arena x))]
  [b0 : (in x (Box (Box I)))]
  [c : (in x (Box (Box I)))]) : i64
  (let
    [b b0]
    [z (& (deref (deref b)).n)]
    (set!
      (deref (deref b))
      (begin
        (set! b c)
        (make 99)))
    (deref z)))

(defstruct W
  (:lifetimes p)
  (m (&mut p I)))

(defstruct WA
  (:lifetimes p)
  (a (&mut p (Array I 2))))

(define (two-level-mut-later-argument
  [a : (& (arena.Arena x))]
  [p : (&mut x (W x))]
  [q : (&mut x (W x))]) : i64
  (let
    [h (in-arena a (box p))]
    [z (& (deref (deref (deref h)).m).n)]
    (put!
      (&mut (deref (deref (deref h)).m))
      (begin
        (set! h (in-arena a (box q)))
        0))
    (deref z)))

(define (two-level-mut-replace-value
  [a : (& (arena.Arena x))]
  [p : (&mut x (W x))]
  [q : (&mut x (W x))]) : i64
  (let
    [h (in-arena a (box p))]
    [z (& (deref (deref (deref h)).m).n)]
    (replace!
      (deref (deref (deref h)).m)
      (begin
        (set! h (in-arena a (box q)))
        (make 99)))
    (deref z)))

(define (two-level-mut-array-ref
  [a : (& (arena.Arena x))]
  [p : (&mut x (WA x))]
  [q : (&mut x (WA x))]) : i64
  (let
    [h (in-arena a (box p))]
    [z (& (array-ref (deref (deref (deref h)).a) 0).n)]
    (put!
      (&mut (array-ref (deref (deref (deref h)).a) 0))
      (begin
        (set! h (in-arena a (box q)))
        0))
    (deref z)))

(define (reassigned-mut-later-argument [p : (&mut x I)] [q : (&mut x I)]) : i64
  (let
    [r p]
    [z (& (deref r).n)]
    (put!
      (&mut (deref r))
      (begin
        (set! r q)
        0))
    (deref z)))

(define (main) : i64
  0)