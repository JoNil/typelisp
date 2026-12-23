;; #12628, #12639: a view cannot be assigned: nor a join of such a view and a
;; value made in the arena.
(import stdlib.arena)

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

(define (f [a : (& (arena.Arena x))] [b : (& x G)] [c : bool]) : i64
  (let
    [u : (in x M)
      (if c
        b.m
        (in-arena a (mm 1)))]
    (set! u (in-arena a (mm 2)))
    u.s.a))

(define (main) : i64
  0)