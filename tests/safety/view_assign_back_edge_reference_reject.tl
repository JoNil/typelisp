;; #12628, #12639: a view cannot be assigned: this read a reference into the
;; view after a later trip's `set!`.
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
    [k : i64 0]
    [r : i64 0]
    [u (& g).m]
    (while (< k 2)
      (let
        [q (& u.s)]
        (set! u (mm (+ k 3)))
        (set! r (+ (* r 10) q.a)))
      (set! k (+ k 1)))
    r))