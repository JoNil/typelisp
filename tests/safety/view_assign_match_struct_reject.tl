;; #12628, #12639: a view cannot be assigned: a field bound by a struct
;; pattern.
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

(defstruct GG
  (g G)
  (n i64))

(define (main) : i64
  (let
    [h (GG (mg 1) 1)]
    [r (& h)]
    (match r.g
      [(G m _)
        (set! m (mm 2))
        m.s.a])))