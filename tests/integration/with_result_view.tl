;; A mutable view that is the result of a `with` or `with-arena` body is the
;; viewed storage, not a copy: writes through it reach the owner, and what it
;; owns keeps one owner. A Copy result is still the value the body read.
(import stdlib.vector)
(import (vector.vector i64) as iv)

(defstruct S
  (a i64)
  (b i64)
  (c i64))

(defstruct M
  (s S)
  (p (Box i64)))

(defstruct One
  (p (Box i64)))

(defstruct Two
  (p (Box i64))
  (n i64))

(defstruct T
  (b (Box i64))
  (x i64)
  (y i64))

(defenum E
  (A T)
  (B i64 i64 i64))

(defstruct H
  (e (Box E))
  (f E)
  (x i64)
  (y i64))

(defstruct G
  (m M)
  (one One)
  (two Two)
  (h H)
  (xs (Array M 2))
  (v iv.Vec)
  (z i64))

(define ends : i64
  0)

(define (end [n : i64]) : unit
  (set! ends (+ ends n)))

(define (clear [r : (&mut G)]) : unit
  (set! r.m.s.a 50))

(define (m-new [n : i64]) : M
  (M (S n 2 3) (box n)))

(define (g-new) : G
  (G
    (m-new 1)
    (One (box 4))
    (Two (box 5) 6)
    (H (box (E.A (T (box 7) 1 2))) (E.A (T (box 7) 1 2)) 1 2)
    (array (m-new 8) (m-new 9))
    (iv.new)
    0))

(define (t-get [t : (& T)]) : i64
  (deref t.b))

(define (direct) : i64
  (let
    [g (g-new)]
    (let
      [v (with ([y 1 end]) (&mut g).m)]
      (set! v.s.a 42))
    g.m.s.a))

(define (box-replaced) : i64
  (let
    [g (g-new)]
    [old
      (let
        [v (with ([y 1 end]) (&mut g).m)]
        (replace! v.p (box 40)))]
    (+ (deref g.m.p) (+ 1 (deref old)))))

(define (through-let) : i64
  (let
    [g (g-new)]
    (let
      [v
        (with
          ([y 1 end])
          (let
            [r (&mut g)]
            r.m))]
      (set! v.s.b 42))
    g.m.s.b))

(define (view-of-view) : i64
  (let
    [g (g-new)]
    (let
      [v
        (with
          ([y 1 end])
          (let
            [u (&mut g).m]
            u))]
      (set! v.s.c 42))
    g.m.s.c))

(define (nested) : i64
  (let
    [g (g-new)]
    (let
      [v
        (with
          ([y 1 end])
          (begin
            (set! ends 0)
            (with ([z 2 end]) (&mut g).m)))]
      (set! v.s.a 39))
    (+ g.m.s.a ends)))

(define (one-word) : i64
  (let
    [g (g-new)]
    [old
      (let
        [v (with ([y 1 end]) (&mut g).one)]
        (replace! v.p (box 38)))]
    (+ (deref g.one.p) (deref old))))

(define (two-words) : i64
  (let
    [g (g-new)]
    (let
      [v (with ([y 1 end]) (&mut g).two)]
      (set! v.n 42))
    g.two.n))

(define (element) : i64
  (let
    [g (g-new)]
    (let
      [v (with ([y 1 end]) (array-ref (&mut g).xs 1))]
      (set! v.s.a 42))
    (let
      [xs (& g.xs)]
      (array-ref xs 1).s.a)))

(define (vector-grown) : i64
  (let
    [g (g-new)]
    (let
      [v (with ([y 1 end]) (&mut g).v)]
      (iv.push-ref! (&mut v) 42))
    (if (= (iv.len (& g.v)) 1)
      (array-ref (iv.view (& g.v)) 0)
      1)))

;; Leaves the loop, and the `with`, before or after the view is made.
(define (early-exit) : i64
  (let
    [g (g-new)]
    [i : i64 0]
    (while true
      (let
        [v
          (with
            ([y 1 end])
            (begin
              (when (= i 3) (break))
              (&mut g).m))]
        (set! v.s.a (+ v.s.a i)))
      (set! i (+ i 1)))
    (+ 38 g.m.s.a)))

(define (parameter-in-with [g : (&mut G)]) : unit
  (let
    [v (with ([y 1 end]) g.m)]
    (set! v.s.a 42)))

(define (parameter-in-arena [g : (&mut G)]) : unit
  (let
    [v (with-arena scratch g.m)]
    (set! v.s.b 42)))

(define (parameter-in-both [g : (&mut G)]) : unit
  (let
    [v (with-arena scratch (with ([y 1 end]) g.m))]
    (set! v.s.c 42)))

;; A pattern binding of a matched view is a view of the matched part.
(define (matched [h : (&mut H)]) : i64
  (begin
    (match (with ([y 1 end]) h.f)
      [(E.A t) (set! t.x 20)]
      [(E.B _ _ _) unit])
    (match (with-arena scratch h.f)
      [(E.A t) (set! t.y 22)]
      [(E.B _ _ _) unit])
    (match (& h.f)
      [(E.A t) (+ t.x t.y)]
      [(E.B _ _ _) 1])))

;; The old box has left `g`, so writing `g`'s new one does not change the
;; variant behind the payload reference `q` (this read a wild pointer).
(define (one-owner) : i64
  (let
    [g (g-new)]
    [old
      (let
        [v (with ([y 1 end]) (&mut g).h)]
        (replace! v.e (box (E.B 1 1 1))))]
    (match (& (deref old))
      [(E.A q)
        (begin
          (set! (deref g.h.e) (E.B 1234567 1 1))
          (+ 35 (t-get q)))]
      [(E.B _ _ _) 1])))

;; A Copy result was read before the cleanup writes the storage it came from.
(define (copy-result) : i64
  (let
    [g (g-new)]
    [s (with ([r (&mut g) clear]) r.m.s)]
    (- (+ g.m.s.a s.b) (* 10 s.a))))

(define (shared) : i64
  (let
    [g (g-new)]
    [v (with ([y 1 end]) (& g).m)]
    (+ 41 v.s.a)))

(define (main) : i64
  (cond
    [(!= (direct) 42) 1]
    [(!= (box-replaced) 42) 2]
    [(!= (through-let) 42) 3]
    [(!= (view-of-view) 42) 4]
    [(!= (nested) 42) 5]
    [(!= (one-word) 42) 6]
    [(!= (two-words) 42) 7]
    [(!= (element) 42) 8]
    [(!= (vector-grown) 42) 9]
    [(!= (early-exit) 42) 10]
    [(let
        [g (g-new)]
        (parameter-in-with (&mut g))
        (!= g.m.s.a 42))
      11]
    [(let
        [g (g-new)]
        (parameter-in-arena (&mut g))
        (!= g.m.s.b 42))
      12]
    [(let
        [g (g-new)]
        (parameter-in-both (&mut g))
        (!= g.m.s.c 42))
      13]
    [(let
        [g (g-new)]
        (!= (matched (&mut g.h)) 42))
      14]
    [(!= (one-owner) 42) 15]
    [(!= (copy-result) 42) 16]
    [(!= (shared) 42) 17]
    [else 42]))