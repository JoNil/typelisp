;; What a lend can name: a constant, which has no variable of its own and gets a
;; slot of its own; a parameter that a self tail call gives a new value, of one
;; and of two words; a value that holds a borrow of another lent one; and values
;; around a gang loop.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)
(import stdlib.string)

(define (close-code [_code : i64]) : unit
  unit)

(defstruct Owner
  (:cleanup cleanup-owner)
  (code i64 (:cleanup close-code)))

(defstruct Wide
  (:cleanup cleanup-wide)
  (code i64 (:cleanup close-code))
  (extra i64))

;; Not inlined: recursive.
(define (far [o : (& o Owner)] [n : i64]) : i64
  (if (> n 1000)
    (far o (- n 1))
    o.code))

(define (far-wide [w : (& w Wide)] [n : i64]) : i64
  (if (> n 1000)
    (far-wide w (- n 1))
    (+ (* w.code 3) w.extra)))

(define (far-text [s : (& s str)] [n : i64]) : i64
  (if (> n 1000)
    (far-text s (- n 1))
    (string.string-length s)))

(define (far-both [a : (& a Owner)] [b : (& b Owner)] [n : i64]) : i64
  (if (> n 1000)
    (far-both a b (- n 1))
    (- (* 10 a.code) b.code)))

;; The value is a constant once the optimizer has looked.
(define (constant [n : i64]) : i64
  (let
    [o : Owner (Owner 5)]
    [w : Wide (Wide 7 2)]
    [s : String "seven c"]
    [sum : i64 (+ (far (& o) n) (+ (far-wide (& w) n) (far-text (& s) n)))]
    (cleanup-owner o)
    (cleanup-wide w)
    sum))

;; The same constant is lent twice, and one constant on every trip.
(define (constants [n : i64]) : i64
  (let
    [sum : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [a : Owner (Owner 6)]
        [b : Owner (Owner 6)]
        [c : Owner (Owner (- 0 1))]
        (set! sum (+ (+ sum (far-both (& a) (& b) i)) (far (& c) i)))
        (cleanup-owner a)
        (cleanup-owner b)
        (cleanup-owner c))
      (set! i (+ i 1)))
    sum))

;; Inlined with a constant, which it lends in turn.
(define (lends-its-parameter [o : Owner] [n : i64]) : i64
  (let
    [seen : i64 (far (& o) n)]
    (cleanup-owner o)
    seen))

;; A borrow of one local is read while another is lent, and both are read after.
(define (nested [n : i64]) : i64
  (let
    [a : Owner (Owner (+ n 1))]
    [ra (& a)]
    [b : Owner (Owner (far ra n))]
    [rb (& b)]
    [c : Owner (Owner (+ (far-both ra rb n) (far rb n)))]
    [sum : i64 (+ (far-both (& c) ra n) (- ra.code rb.code))]
    (cleanup-owner c)
    (cleanup-owner b)
    (cleanup-owner a)
    sum))

;; Two words, lent on the way out of the loop that the tail call becomes, and a
;; one-word owner that changes places with it.
(define (tail-wide [w : Wide] [n : i64]) : i64
  (if (> n 0)
    (let
      [next : Wide (Wide (+ w.extra n) w.code)]
      (cleanup-wide w)
      (tail-wide next (- n 1)))
    (let
      [out : i64 (far-wide (& w) n)]
      (cleanup-wide w)
      out)))

(define (tail-owner [o : Owner] [n : i64] [sum : i64]) : i64
  (if (> n 0)
    (let
      [code : i64 o.code]
      (cleanup-owner o)
      (tail-owner (Owner (+ code n)) (- n 1) (+ sum code)))
    (let
      [out : i64 (+ (* 100 (far (& o) n)) sum)]
      (cleanup-owner o)
      out)))

;; Lent before a gang loop, read in its gangs and lent again after it, and the
;; loop runs once per trip of an outer one that lends too.
(define (gangs [xs : (&mut (__tl_dyn-array i64))] [n : i64]) : i64
  (let
    [sum : i64 0]
    [k : i64 0]
    (while (< k 3)
      (let
        [o : Owner (Owner (+ k n))]
        [r (& o)]
        [code : i64 r.code]
        (foreach
          ([i : i64 0 n])
          (set! (array-ref xs i) (+ (array-ref xs i) code)))
        (set! sum (+ sum (* (far (& o) k) (+ k 1))))
        (cleanup-owner o))
      (set! k (+ k 1)))
    (set! k 0)
    (while (< k n)
      (set! sum (+ (* sum 3) (array-ref xs k)))
      (set! k (+ k 1)))
    sum))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (cond
      [(!= (constant a) 35) 1]
      [(!= (constants (+ a 3)) 212) 2]
      [(!= (lends-its-parameter (Owner 9) a) 9) 3]
      [(!= (nested a) 198) 4]
      [(!= (tail-wide (Wide a 10) (+ a 3)) 31) 5]
      [(!= (tail-owner (Owner a) (+ a 3) 0) 1124) 6]
      [(!= (gangs (&mut xs) (+ a 4)) 11412) 7]
      [else 42])))