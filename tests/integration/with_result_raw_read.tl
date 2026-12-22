;; A move-only `with` result that is not a view was read, or moved out, before
;; the cleanup runs: a cleanup that writes the same storage through a raw
;; pointer does not change it. A raw read is a copy made at the read (SPEC 5.20).
(defstruct M
  (a i64)
  (b i64)
  (c i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (z i64))

(defenum E
  (A M)
  (B i64 i64 i64 i64))

(define (wipe [p : (MutPtr M)]) : unit
  (unsafe
    (set! (deref p).a 99)))

(define (wipe-all [p : (MutPtr M)]) : unit
  (unsafe
    (ptr-write! p (M 99 99 99 (box 99)))))

(define (wipe-g [p : (MutPtr G)]) : unit
  (unsafe
    (set! (deref p).m.a 99)))

(define (wipe-e [p : (MutPtr E)]) : unit
  (unsafe
    (ptr-write! p (E.B 1 1 1 1))))

(define (end [_n : i64]) : unit
  unit)

(define (m-new) : M
  (M 27 2 3 (box 10)))

(define (sum [x : (& M)]) : i64
  (+ (+ x.a x.b) (+ x.c (deref x.p))))

(define (read [p : (MutPtr M)]) : M
  (with
    ([q p wipe])
    (unsafe
      (ptr-read q))))

(define (read-written [p : (MutPtr M)]) : M
  (with
    ([q p wipe-all])
    (unsafe
      (ptr-read q))))

(define (read-field [p : (MutPtr G)]) : M
  (with
    ([q p wipe-g])
    (unsafe
      (deref q).m)))

(define (read-enum [p : (MutPtr E)]) : i64
  (let
    [e
      (with
        ([q p wipe-e])
        (unsafe
          (ptr-read q)))]
    (match (& e)
      [(E.A m) (sum (& m))]
      [(E.B _ _ _ _) 1])))

(define (read-in-arm [p : (MutPtr M)] [raw? : bool]) : M
  (with
    ([q p wipe])
    (if raw?
      (unsafe
        (ptr-read q))
      (m-new))))

(define (read-bound [p : (MutPtr M)]) : M
  (with
    ([q p wipe])
    (let
      [x
        (unsafe
          (ptr-read q))]
      (end 1)
      x)))

(define (read-nested [p : (MutPtr M)]) : M
  (with
    ([q p wipe])
    (with
      ([n 1 end])
      (unsafe
        (ptr-read q)))))

(define (read-local) : i64
  (let
    [m (m-new)]
    [p : (MutPtr M)
      (unsafe
        (ptr-addr-of m))]
    [x
      (with
        ([q p wipe])
        (unsafe
          (ptr-read q)))]
    (sum (& x))))

(define (moved-local) : i64
  (let
    [m (m-new)]
    [p : (MutPtr M)
      (unsafe
        (ptr-addr-of m))]
    [x (with ([q p wipe]) m)]
    (sum (& x))))

(define (moved-field) : i64
  (let
    [g (G (m-new) 1)]
    [p : (MutPtr G)
      (unsafe
        (ptr-addr-of g))]
    [x (with ([q p wipe-g]) g.m)]
    (sum (& x))))

;; Still a view, though `x` was read through a raw pointer.
(define (view-of-raw-read) : i64
  (let
    [g (G (m-new) 1)]
    [p : (MutPtr G)
      (unsafe
        (ptr-addr-of g))]
    [x
      (unsafe
        (ptr-read p))]
    (let
      [v (with ([n 1 end]) (&mut x).m)]
      (set! v.a 42))
    x.m.a))

;; Still a view, through a reference read through a raw pointer.
(define (view-of-raw-reference) : i64
  (let
    [g (G (m-new) 1)]
    [r (&mut g)]
    [p
      (unsafe
        (ptr-addr-of r))]
    (let
      [v
        (with
          ([n 1 end])
          (unsafe
            (ptr-read p)).m)]
      (set! v.a 42))
    g.m.a))

(define (call [f : (-> (MutPtr M) M)]) : i64
  (let
    [m (m-new)]
    [x
      (f
        (unsafe
          (ptr-addr-of m)))]
    (sum (& x))))

(define (main) : i64
  (cond
    [(!= (call read) 42) 1]
    [(!= (call read-written) 42) 2]
    [(!=
        (let
          [g (G (m-new) 1)]
          [x
            (read-field
              (unsafe
                (ptr-addr-of g)))]
          (sum (& x)))
        42)
      3]
    [(!=
        (let
          [e (E.A (m-new))]
          (read-enum
            (unsafe
              (ptr-addr-of e))))
        42)
      4]
    [(!=
        (let
          [m (m-new)]
          [x
            (read-in-arm
              (unsafe
                (ptr-addr-of m))
              true)]
          (sum (& x)))
        42)
      5]
    [(!= (call read-bound) 42) 6]
    [(!= (call read-nested) 42) 7]
    [(!= (read-local) 42) 8]
    [(!= (moved-local) 42) 9]
    [(!= (moved-field) 42) 10]
    [(!= (view-of-raw-read) 42) 11]
    [(!= (view-of-raw-reference) 42) 12]
    [else 42]))