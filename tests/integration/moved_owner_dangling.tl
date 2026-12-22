;; #12572: safe code never reads a dead frame, a freed box or another variant's
;; bytes through a copy taken before its owner moved. `main` returns 42, or the
;; number of the first case that failed.
(defstruct In
  (:lifetimes r)
  (r (& r i64))
  (x i64)
  (y i64))

(defstruct S
  (:lifetimes r)
  (i (In r))
  (b (Box i64)))

(defenum E
  (:lifetimes r)
  (A (In r))
  (B i64 i64 i64))

(defstruct SE
  (:lifetimes r)
  (i (E r))
  (b (Box i64)))

(defstruct V
  (:lifetimes r)
  (s (& r (Slice i64)))
  (n i64))

(defstruct SV
  (:lifetimes r)
  (i (V r))
  (b (Box i64)))

(define failed : i64
  0)
(define steps : i64
  0)

;; Makes `(begin (step) s)` a temporary instead of the place `s`.
(define (step) : unit
  (set! steps (+ steps 1)))

(define (want [n : i64] [got : i64] [expected : i64]) : unit
  (when (and (= failed 0) (!= got expected)) (set! failed n)))

(define (ref-of [q : (In r)]) : (& r i64)
  q.r)

(define (value-of [q : (In r)]) : i64
  (deref q.r))

(define (value-first [q : (In r)] [_n : i64]) : i64
  (deref q.r))

(define (view-value [q : (& (In r))] [_n : i64]) : i64
  (deref q.r))

(define (point-at [s : (S r)] [q : (& r i64)]) : i64
  (set! s.i.r q)
  0)

(define (to-b [s : (SE r)]) : i64
  (set! s.i (B 4096 4096 4096))
  0)

(define (rewrite [p : (&mut (E r))] [q : (& (E r))]) : i64
  (set! (deref p) (B 4096 4096 4096))
  (match q
    [(A v) (deref v.r)]
    [(B _ _ _) 98]))

;; Both return a reference to the caller's `n`, never to the local `b`.
(define (by-let [n : (& r i64)]) : (& r i64)
  (let
    [s (S (In n 1 2) (box 4))]
    [t s.i]
    (let
      [b : i64 55]
      [o : (S b) s]
      (set! o.i.r (& b)))
    (ref-of t)))

(define (by-call [n : (& r i64)]) : (& r i64)
  (let
    [s (S (In n 1 2) (box 4))]
    [t s.i]
    (let
      [b : i64 55]
      (point-at s (& b)))
    (ref-of t)))

;; Overwrites the frame the calls above left behind.
(define (clobber [n : i64]) : i64
  (let
    [a : (Array i64 64) (make-array i64 64)]
    [i : i64 0]
    (while (< i 64)
      (set! (array-ref a i) n)
      (set! i (+ i 1)))
    (array-ref a 3)))

(define (case-1) : i64
  (let
    [n : i64 7]
    [p (by-let (& n))]
    [_c (clobber 99)]
    (deref p)))

(define (case-2) : i64
  (let
    [n : i64 7]
    [p (by-call (& n))]
    [_c (clobber 99)]
    (deref p)))

(define (frames) : unit
  (want 1 (case-1) 7)
  (want 2 (case-2) 7))

(define (case-10) : i64
  (let
    [n : i64 7]
    [s (S (In (& n) 1 2) (box 4))]
    [t s.i]
    (let
      [b : (Box i64) (box 55)]
      [o : (S b) s]
      (set! o.i.r (& (deref b))))
    (let
      [z : (Box i64) (box 66)]
      [q (value-of t)]
      (+ q (* 0 (deref z))))))

(define (case-11) : i64
  (let
    [n : i64 7]
    [s (S (In (& n) 1 2) (box 4))]
    [t s.i]
    (let
      [b : (Box i64) (box 55)]
      (point-at s (& (deref b))))
    (let
      [z : (Box i64) (box 66)]
      [q (value-of t)]
      (+ q (* 0 (deref z))))))

(define (case-12) : i64
  (let
    [n : i64 7]
    [s (S (In (& n) 1 2) (box 4))]
    (value-first
      s.i
      (let
        [b : (Box i64) (box 55)]
        [o : (S b) s]
        (set! o.i.r (& (deref b)))
        3))))

(define (boxes) : unit
  (want 10 (case-10) 7)
  (want 11 (case-11) 7)
  (want 12 (case-12) 7))

(define (case-20) : i64
  (let
    [n : i64 7]
    [s (SE (A (In (& n) 1 2)) (box 4))]
    [t s.i]
    (match t
      [(A v)
        (begin
          (to-b s)
          (view-value (& v) 0))]
      [(B _ _ _) 97])))

(define (case-21) : i64
  (let
    [n : i64 7]
    [s (SE (A (In (& n) 1 2)) (box 4))]
    [t s.i]
    [o s]
    (match (& t)
      [(A v)
        (view-value
          (& v)
          (begin
            (set! o.i (B 4096 4096 4096))
            0))]
      [(B _ _ _) 97])))

(define (case-22) : i64
  (let
    [n : i64 7]
    [s (A (In (& n) 1 2))]
    (rewrite
      (&mut
        (begin
          (step)
          s))
      (& s))))

(define (case-23) : i64
  (let
    [n : i64 7]
    [v (array (A (In (& n) 1 2)) (A (In (& n) 1 2)))]
    [t : i64 0]
    (for [e v]
      (match e
        [(A q)
          (begin
            (set! (array-ref v 0) (B 4096 4096 4096))
            (set! (array-ref v 1) (B 4096 4096 4096))
            (set! t (+ t (deref q.r))))]
        [(B _ _ _) (set! t (+ t 90))]))
    t))

;; An operand of a tail call returns early after moving the forwarded parameter.
(define (after [n : i64] [_s : (SE r)]) : i64
  n)

(define (early-operand [s : (SE r)]) : i64
  (after
    (match s.i
      [(A v)
        (return
          (begin
            (to-b s)
            (view-value (& v) 0)))]
      [(B _ _ _) 97])
    s))

(define (case-24) : i64
  (let
    [n : i64 7]
    (early-operand (SE (A (In (& n) 1 2)) (box 4)))))

(define (variants) : unit
  (want 20 (case-20) 7)
  (want 21 (case-21) 7)
  (want 22 (case-22) 7)
  (want 23 (case-23) 14)
  (want 24 (case-24) 7))

(define (case-30) : i64
  (let
    [a (make-array i64 32)]
    [s (SV (V (& a) 9) (box 4))]
    [t s.i]
    [o s]
    (set! o.i.s (slice-view a 0 5))
    (array-length t.s)))

(define (slices) : unit
  (want 30 (case-30) 32))

(define (main) : i64
  (frames)
  (boxes)
  (variants)
  (slices)
  (if (= failed 0)
    42
    failed))