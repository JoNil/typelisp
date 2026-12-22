;; #12628, #12639: a view cannot be assigned: nor can a call's result that
;; views a value in an arena.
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

(define (get [h : (& p G)]) : (in p M)
  h.m)

(define (f [a : (& (arena.Arena x))] [b : (& x G)]) : i64
  (let
    [u (get b)]
    (set! u (in-arena a (mm 2)))
    u.s.a))

(define (main) : i64
  0)