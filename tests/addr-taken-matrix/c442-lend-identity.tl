;; `=` on an owner asks whether both sides are the same owner, by address. Two
;; owners of one value are different, one owner is the same as itself, through
;; however many borrows, so a borrow's address stands for its variable and not for
;; the value in it. An optimizer that finds two values equal, or constant, must not
;; let their borrows share a variable, nor give each borrow of one its own.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)

(define (close-code [_code : i64]) : unit
  unit)

(defstruct Owner
  (:cleanup cleanup-owner)
  (code i64 (:cleanup close-code)))

(defstruct Wide
  (:cleanup cleanup-wide)
  (code i64 (:cleanup close-code))
  (extra i64))

(define (same? [x : (& Owner)] [y : (& Owner)]) : bool
  (= (deref x) (deref y)))

(define (wide-same? [x : (& Wide)] [y : (& Wide)]) : bool
  (= (deref x) (deref y)))

;; Not inlined: recursive.
(define (far-same? [x : (& Owner)] [y : (& Owner)] [n : i64]) : bool
  (if (> n 1000)
    (far-same? x y (- n 1))
    (= (deref x) (deref y))))

;; 1 for each wrong answer.
(define (wrong [is : bool] [should : bool]) : i64
  (if (= is should)
    0
    1))

(define (constants [n : i64]) : i64
  (let
    [x : Owner (Owner 5)]
    [y : Owner (Owner 5)]
    [r (& x)]
    [bad : i64
      (+
        (+ (wrong (same? (& x) (& y)) false) (wrong (same? (& x) (& x)) true))
        (+
          (wrong (same? r (& x)) true)
          (+
            (wrong (far-same? (& x) (& y) n) false)
            (wrong (far-same? r (& x) n) true))))]
    (cleanup-owner x)
    (cleanup-owner y)
    bad))

;; Computed twice the same way.
(define (equal-values [n : i64]) : i64
  (let
    [x : Owner (Owner (+ (* n 3) 1))]
    [y : Owner (Owner (+ (* n 3) 1))]
    [bad : i64
      (+
        (wrong (same? (& x) (& y)) false)
        (+
          (wrong (far-same? (& y) (& y) n) true)
          (wrong (far-same? (& x) (& y) n) false)))]
    (cleanup-owner x)
    (cleanup-owner y)
    bad))

(define (wides [n : i64]) : i64
  (let
    [x : Wide (Wide n 7)]
    [y : Wide (Wide n 7)]
    [r (& x)]
    [bad : i64
      (+
        (wrong (wide-same? (& x) (& y)) false)
        (+
          (wrong (wide-same? r (& x)) true)
          (wrong (wide-same? (& y) (& y)) true)))]
    (cleanup-wide x)
    (cleanup-wide y)
    bad))

;; Both owners outside the loop, or both made anew on every trip.
(define (loops [n : i64]) : i64
  (let
    [x : Owner (Owner n)]
    [y : Owner (Owner n)]
    [r (& x)]
    [bad : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [a : Owner (Owner i)]
        [b : Owner (Owner i)]
        [ra (& a)]
        (set!
          bad
          (+
            (+
              (+ bad (wrong (same? r (& x)) true))
              (wrong (same? r (& y)) false))
            (+
              (+ (wrong (same? ra (& a)) true) (wrong (same? ra (& b)) false))
              (wrong (far-same? ra (& b) i) false))))
        (cleanup-owner a)
        (cleanup-owner b))
      (set! i (+ i 1)))
    (cleanup-owner x)
    (cleanup-owner y)
    bad))

;; A new pair of equal owners for each turn of a self tail call.
(define (turns [x : Owner] [y : Owner] [n : i64] [bad : i64]) : i64
  (let
    [r (& x)]
    [now : i64
      (+ bad (+ (wrong (same? r (& y)) false) (wrong (same? r (& x)) true)))]
    (cleanup-owner x)
    (cleanup-owner y)
    (if (> n 0)
      (turns (Owner n) (Owner n) (- n 1) now)
      now)))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    (cond
      [(!= (constants a) 0) 1]
      [(!= (equal-values a) 0) 2]
      [(!= (wides a) 0) 3]
      [(!= (loops (+ a 5)) 0) 4]
      [(!= (turns (Owner 4) (Owner 4) (+ a 3) 0) 0) 5]
      [else 42])))