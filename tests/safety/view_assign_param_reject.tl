;; #12628, #12639: a view cannot be assigned: a parameter of a view type.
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

(define (f [_h : (& p G)] [u : (in p M)]) : i64
  (set! u (mm 2))
  u.s.a)

(define (main) : i64
  0)