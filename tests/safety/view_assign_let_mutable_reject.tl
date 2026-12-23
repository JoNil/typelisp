;; #12628, #12639: a view cannot be assigned: nor can one read through `(&mut
;; g)`, whose fields can.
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

(define (main) : i64
  (let
    [g (mg 1)]
    [u (&mut g).m]
    (set! u.s.a 3)
    (set! u (mm 2))
    u.s.a))