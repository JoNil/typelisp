;; #12628: a later operand assigns the view an earlier operand reads or borrows.
;; The earlier one keeps the storage the view looked at.
(import stdlib.io)

(defstruct S
  (a i64)
  (b i64)
  (c i64))

(defstruct M
  (n i64)
  (s S)
  (p (Box i64)))

(defstruct G
  (m M)
  (n i64))

(define failures : i64
  0)

(define (mm [n : i64]) : M
  (M n (S n 2 3) (box n)))

(define (mg [n : i64]) : G
  (G (mm n) n))

(define (whole [m : (& M)] [n : i64]) : i64
  (+ (* 100 m.n) (+ (* 10 m.s.a) n)))

(define (part [s : (& S)] [n : i64]) : i64
  (+ (* 10 s.a) n))

(define (number [m : (& i64)] [n : i64]) : i64
  (+ (* 10 (deref m)) n))

(define (check
  ;; Read by the format template. lint-allow: unused-variable
  [name : String]
  [got : i64]
  [want : i64]) : unit
  (when
    (!= got want)
    (io.println "{name}: got {got}, want {want}")
    (set! failures (+ failures 1))))

(define (borrowed) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    (whole
      (& u)
      (begin
        (set! u (mm 4))
        u.n))))

(define (borrowed-mut) : i64
  (let
    [g (mg 1)]
    [u (&mut g).m]
    (set! u.s.a 2)
    (whole
      (& u)
      (begin
        (set! u (mm 4))
        u.n))))

(define (borrowed-indirect) : i64
  (let
    [g (mg 1)]
    [f whole]
    [u (& g).m]
    (f
      (& u)
      (begin
        (set! u (mm 4))
        u.n))))

(define (borrowed-arm [c : bool]) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    (whole
      (& u)
      (if c
        (begin
          (set! u (mm 4))
          u.n)
        5))))

(define (borrowed-part) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    (part
      (& u.s)
      (begin
        (set! u (mm 4))
        u.n))))

(define (borrowed-number) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    (number
      (& u.n)
      (begin
        (set! u (mm 4))
        u.n))))

(define (added) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    (+
      (* 10 u.n)
      (begin
        (set! u (mm 4))
        u.n))))

(define (constructed) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    [t
      (S
        u.n
        (begin
          (set! u (mm 4))
          u.n)
        0)]
    (+ (* 10 t.a) t.b)))

(define (main) : i64
  (begin
    (check "borrowed" (borrowed) 114)
    (check "borrowed mut" (borrowed-mut) 124)
    (check "borrowed indirect" (borrowed-indirect) 114)
    (check "borrowed arm" (borrowed-arm true) 114)
    (check "borrowed arm not taken" (borrowed-arm false) 115)
    (check "borrowed part" (borrowed-part) 14)
    (check "borrowed number" (borrowed-number) 14)
    (check "added" (added) 14)
    (check "constructed" (constructed) 14)
    (if (= failures 0)
      42
      1)))