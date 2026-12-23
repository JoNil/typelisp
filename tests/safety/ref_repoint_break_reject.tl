;; A reference repointed on some path still points at its old target on the
;; others (the paths of #10400, there of a view): after a `break` before the
;; `set!`.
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
    (while true
      (when c (break))
      (set! p b)
      (when (= i 1) (break))
      (set! i (+ i 1)))
    (set! a.m (mm 3))
    (read-m (& p.m))))

(define (main) : i64
  0)