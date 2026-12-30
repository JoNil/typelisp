;; #12823: a global box in an arena is a global like any other. Nothing moves out
;; of it, no function that may write it is called while its contents are borrowed.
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

(defstruct Token
  (:cleanup cleanup-token)
  (digit i64 (:cleanup drop-digit)))

(define g-owner
  (arena.make-atomic))
(define one
  (in-arena g-owner (box (I (K (box 7) 7) 7))))
(define two
  (in-arena g-owner (box (box (I (K (box 7) 7) 7)))))
(define variant
  (in-arena g-owner (box (V.A (K (box 7) 7)))))

(define (part!) : unit
  (set! (deref one).k (K (box 99) 99)))

(define (whole!) : unit
  (set! (deref one) (I (K (box 99) 99) 99)))

(define (swap!) : unit
  (let
    [_old (replace! (deref one).n 99)]
    unit))

(define (put! [k : (&mut K)]) : unit
  (set! k.n 99))

(define (lend!) : unit
  (put! (&mut (deref one).k)))

(define (named!) : unit
  (let
    [k (&mut (deref one).k)]
    (set! (deref k.b) 99)))

(define (inner!) : unit
  (set! (deref (deref two)).k.n 99))

(define (variant!) : unit
  (set! (deref variant) (V.B 1234567 1)))

(define (cleanup-one! [_x : i64]) : unit
  (part!))

(define (drop-digit [_digit : i64]) : unit
  (part!))

(define (count) : i64
  (deref one).k.n)

(define (run [f : (-> unit)]) : unit
  (f))

(define (digit [t : (& Token)]) : i64
  t.digit)

(define (eat [k : K]) : i64
  k.n)

;; Calls under a borrow of the contents.
(define (set-part) : i64
  (let
    [z (& (deref one).k)]
    (part!)
    z.n))

(define (set-whole) : i64
  (let
    [z (& (deref one).k.b)]
    (whole!)
    (deref (deref z))))

(define (replace-part) : i64
  (let
    [z (& (deref one).n)]
    (swap!)
    (deref z)))

(define (lend-part) : i64
  (let
    [z (& (deref one).k)]
    (lend!)
    z.n))

(define (write-through-a-name) : i64
  (let
    [y (& (deref one).k)]
    [z y]
    (named!)
    (deref z.b)))

(define (function-value) : i64
  (let
    [z (& (deref one).k)]
    (run part!)
    z.n))

(define (closure) : i64
  (let
    [z (& (deref one).k)]
    (run
      (lambda () : unit
        (whole!)))
    z.n))

(define (nested) : i64
  (let
    [q (& (deref two))]
    [z (& (deref (deref q)).k)]
    (inner!)
    z.n))

(define (of-an-enum) : i64
  (match (& (deref variant))
    [(A k)
      (let
        [z k]
        (variant!)
        (deref z.b))]
    [(B _ _) 0]))

(define (enum-function-value) : i64
  (match (& (deref variant))
    [(A k)
      (run variant!)
      (deref k.b)]
    [(B _ _) 0]))

(define (parameter [z : (& K)]) : i64
  (begin
    (part!)
    z.n))

(define (argument) : i64
  (parameter (& (deref one).k)))

(define (read-under-a-mut) : i64
  (let
    [z (&mut (deref one).k)]
    (set! z.n (+ (count) 1))
    z.n))

(define (with-cleanup) : i64
  (let
    [z (& (deref one).k)]
    (with ([x 1 cleanup-one!]) unit)
    z.n))

(define (temporary-cleanup) : i64
  (let
    [z (& (deref one).k)]
    [n (digit (& (Token 1)))]
    (+ n z.n)))

(define (to-a-thread) : i64
  (let
    [z (& (deref one).k)]
    [r
      (ti.spawn
        (lambda () : i64
          (begin
            (part!)
            1)))]
    (match r
      [(ti.I64SpawnOk h) (+ z.n (ti.join-value-or (ti.join h) 0))]
      [(ti.I64SpawnErr _) z.n])))

(define (in-a-loop) : i64
  (let
    [i : i64 0]
    [sum : i64 0]
    (while (< i 2)
      (match (& (deref one))
        [(I k _)
          (begin
            (part!)
            (+= sum k.n))])
      (+= i 1))
    sum))

;; Accesses in the body itself.
(define (set-directly) : i64
  (let
    [z (& (deref one).k)]
    (set! (deref one).k.n 99)
    z.n))

(define (lend-directly) : i64
  (let
    [z (& (deref one).k)]
    (put! (&mut (deref one).k))
    z.n))

;; Moves out.
(define (move-part) : i64
  (let
    [k (deref one).k]
    k.n))

(define (move-contents) : i64
  (let
    [i (deref one)]
    i.k.n))

(define (move-inner-box) : i64
  (let
    [h (deref two)]
    (deref h).n))

(define (move-argument) : i64
  (eat (deref one).k))

(define (move-by-match) : i64
  (match (deref variant)
    [(A k) k.n]
    [(B _ _) 0]))

(define (move-in-a-closure) : i64
  (let
    [f
      (lambda () : i64
        (let
          [k (deref one).k]
          k.n))]
    (f)))

(define (replace-takes) : i64
  (let
    [k (replace! (deref one).k (K (box 1) 1))]
    k.n))

;; Interactions with #13336 (two-phase/replace/cleanup-part/name-reached)
;; and #13337 (ref-pin/reassigned ref cursor).
(defstruct WithToken
  (:cleanup cleanup-with-token)
  (tok Token (:owned))
  (n i64))

(defstruct HoldBox
  (b (Box I))
  (n i64))

(define token-box
  (in-arena g-owner (box (WithToken (Token 1) 2))))
(define held-box
  (in-arena g-owner (HoldBox (box (I (K (box 7) 7) 7)) 1)))

(define (put-n! [k : (&mut K)] [v : i64]) : unit
  (set! k.n v))

(define (held-box!) : unit
  (set! (deref held-box.b).k.n 99))

(define (two-phase-write) : i64
  (begin
    (put-n!
      (&mut (deref one).k)
      (begin
        (part!)
        5))
    (deref one).k.n))

(define (replace-rhs-write) : i64
  (replace!
    (deref one).n
    (begin
      (part!)
      2)))

(define (nested-replace-rhs-write) : i64
  (replace!
    (deref (deref two)).n
    (begin
      (inner!)
      2)))

(define (call-then-borrow-box) : i64
  (let
    [z (& (deref one).k)]
    (part!)
    (let
      [y (& one)]
      (+ z.n (deref (deref y)).n))))

(define (struct-box-call) : i64
  (let
    [z (& (deref held-box.b).k)]
    (held-box!)
    z.n))

(define (struct-box-move) : i64
  (let
    [k (deref held-box.b).k]
    k.n))

(define (move-cleanup-part) : i64
  (let
    [t (deref token-box).tok]
    t.digit))

(define (pinned-ref-reborrow) : i64
  (let
    [r (& (deref one).k)]
    [p (& r)]
    (part!)
    (+ (deref p).n r.n)))

(define (cursor-under-borrow [p : (& a I)]) : i64
  (let
    [r (& p.k)]
    [i : i64 0]
    [acc : i64 0]
    (while (< i 2)
      (begin
        (+= acc r.n)
        (set! r (& p.k))
        (part!)
        (+= i 1)))
    acc))

(define (call-cursor-under-borrow) : i64
  (cursor-under-borrow (& (deref one))))

;; Recursive box contents kept whole inside a plain global or global arena box.
(defenum Rec
  (Leaf (Box i64))
  (More (Box Rec)))

(defstruct PairRec
  (r (Box Rec))
  (n i64))

(define rec-plain
  (box (Rec.Leaf (box 7))))
(define rec-arena
  (in-arena g-owner (box (PairRec (box (Rec.Leaf (box 7))) 1))))

(define (move-rec-arena) : i64
  (let
    [x (deref (deref rec-arena).r)]
    (match x
      [(Rec.Leaf b) (deref b)]
      [(Rec.More _) 0])))

(define (move-rec-plain) : i64
  (let
    [x (deref rec-plain)]
    (match x
      [(Rec.Leaf b) (deref b)]
      [(Rec.More _) 0])))

(define (match-rec-arena) : i64
  (match (deref (deref rec-arena).r)
    [(Rec.Leaf b) (deref b)]
    [(Rec.More _) 0]))

(define (main) : i64
  0)