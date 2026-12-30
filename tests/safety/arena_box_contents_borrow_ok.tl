;; #12805: what stays valid with a box in an arena: a borrow of its contents
;; outlives its name, and a new box in the name leaves the old contents alone.
;; Exit 42.
(import stdlib.arena)
(import stdlib.thread)
(import (thread.handle i64) as ti)

(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (n i64))

(defstruct Token
  (:cleanup cleanup-token)
  (digit i64 (:cleanup drop-digit)))

(define g-owner
  (arena.make-atomic))
(define dropped : i64
  0)

(define (drop-digit [digit : i64]) : unit
  (set! dropped (+ dropped digit)))

(define (make [n : i64]) : I
  (I (K (box n) n) n))

(define (outlives-its-name) : i64
  (let
    [z
      (let
        [h (in-arena g-owner (box (make 1)))]
        (& (deref h).k))]
    z.n))

(define (contents [_a : (& (arena.Arena x))] [h : (in x (Box I))]) : (& x K)
  (& (deref h).k))

(define (new-box-under-a-borrow) : i64
  (let
    [h (in-arena g-owner (box (make 2)))]
    [z (& (deref h).k)]
    (set! h (in-arena g-owner (box (make 99))))
    z.n))

(define (new-box-after-a-part) : i64
  (let
    [h (in-arena g-owner (box (box (box (make 3)))))]
    [k (deref (deref (deref h))).k]
    (set! h (in-arena g-owner (box (box (box (make 4))))))
    (let
      [m h]
      (set! (deref (deref (deref m))).k.n 5)
      (+ k.n (deref (deref (deref m))).n))))

(define (sibling-stays-borrowed) : i64
  (let
    [h (in-arena g-owner (box (make 5)))]
    [z (& (deref h).n)]
    [k (deref h).k]
    (+ (- k.n 5) (deref z))))

(define (move-after-the-last-use) : i64
  (let
    [h (in-arena g-owner (box (make 6)))]
    [z (& (deref h).k)]
    [n z.n]
    [m h]
    (set! (deref m).k.n 99)
    n))

(define (to-a-thread) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    (match (ti.spawn
      (lambda () : i64
        (deref h).n))
      [(ti.I64SpawnErr _) 99]
      [(ti.I64SpawnOk w)
        (match (ti.join w)
          [(ti.I64JoinOk n) n]
          [_ 98])])))

(define (cleanup-contents) : i64
  (let
    [h (in-arena g-owner (box (Token 4)))]
    [n (deref h).digit]
    [t (deref h)]
    (cleanup-token t)
    (+ (- n 4) dropped)))

;; Those from here on give 0. A part of the new box is taken while the old contents
;; are still borrowed.
(define (new-box-then-part) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    [z (& (deref h).n)]
    (set! h (in-arena g-owner (box (make 1))))
    (let
      [k (deref h).k]
      (- (+ (deref z) k.n) 8))))

(define (part-then-new-box) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    [z (& (deref h).n)]
    [k (deref h).k]
    (set! h (in-arena g-owner (box (make 1))))
    (- (+ (deref z) k.n) 14)))

(define (fresh [a : (& (arena.Arena x))] [n : i64]) : (in x (Box I))
  (in-arena a (box (make n))))

(define (store-through-outer-box
  [a : (& (arena.Arena x))]
  [h0 : (in x (Box I))]
  [o0 : (in x (Box (Box I)))]) : i64
  (let
    [h h0]
    [o o0]
    [z (& (deref h).n)]
    (set! h (fresh a 1))
    (let
      [n (deref z)]
      (set! (deref o) h)
      (- n 7))))

(define (spoil [w : (Box (&mut x I))]) : unit
  (set! (deref (deref w)).n 99))

;; A new box holding another `&mut` frees what the old one refers to.
(define (new-box-of-a-reference [p : (&mut x I)] [q : (&mut x I)]) : i64
  (let
    [a (arena.make)]
    [h (in-arena (& a) (box p))]
    [z (& (deref (deref h)).n)]
    (set! h (in-arena (& a) (box q)))
    (spoil h)
    (- (deref z) 7)))

;; A store into the box writes the place of the reference, not what it refers to.
(define (new-reference-in-the-box [p : (&mut x I)] [q : (&mut x I)]) : i64
  (let
    [a (arena.make)]
    [h (in-arena (& a) (box p))]
    [z (& (deref (deref h)).n)]
    (set! (deref h) q)
    (- (deref z) 7)))

(define (reference-moved-after-its-last-use) : i64
  (let
    [q (make 7)]
    [h (in-arena g-owner (box (&mut q)))]
    [z (& (deref (deref h)).n)]
    [n (deref z)]
    (spoil h)
    (- n 7)))

(define flag : i64
  1)

(define (same [n : i64]) : i64
  n)

(define (add! [p : (&mut i64)] [n : i64]) : i64
  (set! (deref p) (+ (deref p) n))
  (deref p))

;; A new box stored inside an operand: no place that waits goes through `h`.
(define (new-box-in-an-operand) : i64
  (let
    [unrelated : i64 0]
    (add!
      (&mut unrelated)
      (same
        (let
          [h (in-arena g-owner (box (make 7)))]
          [z (& (deref h).n)]
          (set! h (in-arena g-owner (box (make 1))))
          (let
            [m h]
            (set! (deref m).n 99)
            (- (deref z) 7)))))))

(define (new-box-in-an-operand-after-a-part) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    [k (deref h).k]
    (same
      (begin
        (set! h (in-arena g-owner (box (make 1))))
        flag))
    (let
      [m h]
      (- (+ k.n (deref m).n) 8))))

;; What the refused programs become. A value that stores a new box is bound
;; before the place is formed (`arena_box_stored_while_waiting_reject.tl`).
(define (value-bound-first) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    [z (& (deref h).n)]
    [n : i64
      (begin
        (set! h (in-arena g-owner (box (make 1))))
        99)]
    (set! (deref h).n n)
    (- (deref z) 7)))

(define (read-i64 [p : (& i64)]) : i64
  (deref p))

;; So is a value that also borrows the old contents, before the box moves.
(define (borrowing-value-bound-first
  [a : (& (arena.Arena x))]
  [h0 : (in x (Box I))]
  [o : (in x (Box I))]) : i64
  (let
    [h h0]
    [z : (& x i64) (& (deref o).n)]
    [base : i64 (read-i64 z)]
    [n : i64
      (begin
        (set! z (& (deref h).n))
        (set! h (fresh a 1))
        99)]
    (set! (deref (deref h).k.b) n)
    (let
      [m h]
      (- (+ base (read-i64 z) (deref m).n) 11))))

;; The new box is stored on every path, not on one.
(define (new-box-on-every-path) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    [z (& (deref h).n)]
    (if (= flag 1)
      (set! h (in-arena g-owner (box (make 1))))
      (set! h (in-arena g-owner (box (make 2)))))
    (let
      [m h]
      (set! (deref m).n 99)
      (- (deref z) 7))))

;; The borrow ends before a closure takes the box.
(define (captured-after-the-last-use) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    [z (& (deref h).n)]
    [n (deref z)]
    [read
      (lambda () : i64
        (deref h).n)]
    (- (read) n)))

;; `replace!` hands out the old reference, and the box can move.
(define (new-reference-then-move [p : (&mut x I)] [q : (&mut x I)]) : i64
  (let
    [a (arena.make)]
    [h (in-arena (& a) (box p))]
    [old (replace! (deref h) q)]
    [z (& (deref old).n)]
    (spoil h)
    (- (deref z) 7)))

;; The `&mut` into the contents is done before their holder is borrowed.
(define (borrowed-after-the-last-use [p : (&mut x I)]) : i64
  (let
    [a (arena.make)]
    [t (in-arena (& a) (tuple (box p) 0))]
    [z (&mut (deref (deref (tuple-ref t 0))).k)]
    [n z.n]
    [y (& t)]
    (- (deref (deref (tuple-ref (deref y) 0))).k.n n)))

(define (bump! [p : (&mut I)]) : unit
  (set! (deref p).n 8))

;; Writing through an earlier loan of replaced contents does not touch a moved
;; box name.
(define (write-old-loan-after-move) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    [r (&mut (deref h))]
    (set! h (in-arena g-owner (box (make 1))))
    (let
      [m h]
      (bump! r)
      (- (+ (deref r).n (deref m).n) 9))))

(define (write-old-nested-loan-after-move) : i64
  (let
    [h (in-arena g-owner (box (box (make 7))))]
    [r (&mut (deref (deref h)))]
    (set! h (in-arena g-owner (box (box (make 1)))))
    (let
      [m h]
      (bump! r)
      (- (+ (deref r).n (deref (deref m)).n) 9))))

(define (replace-old-loan-after-move) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    [r (&mut (deref h))]
    (set! h (in-arena g-owner (box (make 1))))
    (let
      [m h]
      [w (replace! (deref r) (make 5))]
      (- (+ w.n (deref m).n) 8))))

(define (store-old-loan-while-box-replaced) : i64
  (let
    [h (in-arena g-owner (box (make 7)))]
    [r (&mut (deref h))]
    (set!
      (deref r).n
      (begin
        (set! h (in-arena g-owner (box (make 1))))
        8))
    (let
      [m h]
      (- (+ (deref r).n (deref m).n) 9))))

(define (main) : i64
  (+
    (write-old-loan-after-move)
    (write-old-nested-loan-after-move)
    (replace-old-loan-after-move)
    (store-old-loan-while-box-replaced)
    (new-box-then-part)
    (part-then-new-box)
    (store-through-outer-box
      (& g-owner)
      (in-arena g-owner (box (make 7)))
      (in-arena g-owner (box (box (make 3)))))
    (let
      [p (make 7)]
      [q (make 7)]
      (+
        (new-box-of-a-reference (&mut p) (&mut q))
        (new-reference-in-the-box (&mut p) (&mut q))
        (new-reference-then-move (&mut p) (&mut q))
        (borrowed-after-the-last-use (&mut p))))
    (reference-moved-after-its-last-use)
    (new-box-in-an-operand)
    (new-box-in-an-operand-after-a-part)
    (value-bound-first)
    (borrowing-value-bound-first
      (& g-owner)
      (in-arena g-owner (box (make 7)))
      (in-arena g-owner (box (make 3))))
    (new-box-on-every-path)
    (captured-after-the-last-use)
    (outlives-its-name)
    (contents (& g-owner) (in-arena g-owner (box (make 10)))).n
    (new-box-under-a-borrow)
    (new-box-after-a-part)
    (sibling-stays-borrowed)
    (move-after-the-last-use)
    (to-a-thread)
    (cleanup-contents)))