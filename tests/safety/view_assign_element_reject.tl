;; #12628, #12639: a view cannot be assigned: an array element.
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

(defstruct Row
  (xs (Array M 2)))

(define (main) : i64
  (let
    [r (Row (array (mm 1) (mm 2)))]
    [u (array-ref (& r).xs 0)]
    (set! u (mm 3))
    u.s.a))