;; #12655/#12657: valid repointed reference cursors, explicit (& (deref r)) reborrows,
;; set! r after (& r) ends, direct ref passing, two-phase (&mut r), and scope-returned (& r).
(defstruct M
  (a i64)
  (b i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M)
  (q M))

(define (mg) : G
  (G (M 1 0 (box 1)) (M 2 0 (box 2)) (M 3 0 (box 3))))

(define (rm [m : (& M)]) : i64
  m.a)

(define (id-mut [m : (&mut a M)]) : (&mut a M)
  m)

(define (get-ref [x : (& a M)]) : (& a M)
  (let
    [r x]
    (& r)))

(define (shared-cursor) : i64
  (let
    [g (mg)]
    [u (& g.m)]
    [r : i64 0]
    [i : i64 0]
    (while (< i 2)
      (begin
        (set! r (+ (* r 10) u.a))
        (set! u (& g.o))
        (set! i (+ i 1))))
    r))

(define (mut-cursor) : i64
  (let
    [g (mg)]
    [u (&mut g.m)]
    [i : i64 0]
    (while (< i 2)
      (begin
        (set! u.a (+ u.a 10))
        (set! u (&mut g.o))
        (set! i (+ i 1))))
    (+ g.m.a g.o.a)))

(define (deref-reborrow-and-repoint [c : bool]) : i64
  (let
    [g (mg)]
    [r
      (if c
        (& g.m)
        (& g.o))]
    [rr (& (deref r))]
    (set! r (& g.o))
    (+ (rm (deref rr)) (rm r))))

(define (repoint-after-borrow-ends [c : bool]) : i64
  (let
    [g (mg)]
    [r
      (if c
        (& g.m)
        (& g.o))]
    [first : i64
      (let
        [rr (& r)]
        (rm (deref rr)))]
    (set! r (& g.o))
    (+ first (rm r))))

(define (get-mut [x : (&mut a M)]) : (&mut a M)
  (let
    [r x]
    (id-mut (&mut r))))

(define (two-phase-and-scope-return [c : bool]) : i64
  (let
    [g (mg)]
    [r
      (if c
        (&mut g.m)
        (&mut g.o))]
    [rr (id-mut (&mut r))]
    [v1 rr.a]
    [v2 (get-ref (& g.q)).a]
    [v3 (get-mut (&mut g.m)).a]
    (+ v1 v2 (- v3 1))))

(define (main) : i64
  ;; 12 + 23 + 3 + 3 + 4 - 3 = 42
  (-
    (+
      (shared-cursor)
      (mut-cursor)
      (deref-reborrow-and-repoint true)
      (repoint-after-borrow-ends true)
      (two-phase-and-scope-return true))
    3))