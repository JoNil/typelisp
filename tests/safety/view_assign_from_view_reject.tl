;; #12628, #12639: a view cannot be assigned: not even another view; a
;; reference can be repointed.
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

(define (first-of [m : (& M)]) : i64
  m.s.a)

(define (main) : i64
  (let
    [g (mg 1)]
    [h (mg 2)]
    [u (& g).m]
    [v (& h).m]
    [first (first-of (& u))]
    (set! u v)
    (+ first (first-of (& u)))))