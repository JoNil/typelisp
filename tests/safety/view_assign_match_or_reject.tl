;; #12628, #12639: a view cannot be assigned: a payload bound by an or-pattern.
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

(defenum E
  (One G)
  (Same G)
  (Two i64))

(defstruct H
  (e E)
  (n i64))

(define (main) : i64
  (let
    [h (H (One (mg 1)) 1)]
    [r (& h)]
    (match r.e
      [(or (One p) (Same p))
        (set! p (mg 2))
        p.s.a]
      [(Two n) n])))