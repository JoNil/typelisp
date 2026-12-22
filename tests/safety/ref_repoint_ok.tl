;; A reference repointed on every path to a use no longer keeps its old target
;; borrowed.
(defstruct S
  (a i64)
  (b i64))

(defstruct M
  (s S)
  (p (Box i64)))

(defstruct G
  (m M)
  (s S))

(define (mm [n : i64]) : M
  (M (S n 2) (box n)))

(define (mg [n : i64]) : G
  (G (mm n) (S n 2)))

(define (read-m [m : (& M)]) : i64
  m.s.a)

(define (read-g [g : (& G)]) : i64
  g.m.s.a)

(define (f [a : (&mut t G)] [b : (& t G)] [c : bool]) : i64
  (let
    [p : (& t G) (& (deref a))]
    [i : i64 0]
    [r : i64 0]
    (if c
      (set! p b)
      (begin
        (set! r 2)
        (set! p b)))
    (set! a.m (mm 3))
    (while (< i 2)
      (set! p b)
      (set! a.m (mm 4))
      (set! r (+ r p.s.a))
      (set! i (+ i 1)))
    r))

(define (main) : i64
  0)