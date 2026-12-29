;; Loops that the optimizer copies while they lend a value: it unrolls them,
;; peels and versions them, and unswitches them. Each copy of the loop has its
;; own copy of the value, so each has to lend that one. A copy that lent the
;; value of the loop it came from would read another trip's.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)
(import stdlib.iterator)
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

(define (text-of [n : i64]) : String
  (cond
    [(= (bit-and n 3) 0) "a"]
    [(= (bit-and n 3) 1) "bcd"]
    [(= (bit-and n 3) 2) "efghi"]
    [else "jklmnop"]))

;; A few trips, known at compile time: every trip becomes its own code.
(define (all-trips [a : i64]) : i64
  (let
    [sum : i64 0]
    [i : i64 0]
    (while (< i 4)
      (let
        [o : Owner (Owner (+ (* i 10) a))]
        (set! sum (+ (* sum 2) (far (& o) i)))
        (cleanup-owner o))
      (set! i (+ i 1)))
    sum))

(define (all-trips-wide [a : i64]) : i64
  (let
    [sum : i64 0]
    [i : i64 0]
    (while (< i 3)
      (let
        [w : Wide (Wide (+ i a) (* i i))]
        (set! sum (+ (* sum 2) (far-wide (& w) i)))
        (cleanup-wide w))
      (set! i (+ i 1)))
    sum))

(define (all-trips-text [a : i64]) : i64
  (let
    [sum : i64 0]
    [i : i64 0]
    (while (< i 4)
      (let
        [s : String (text-of (+ i a))]
        (set! sum (+ (* sum 10) (far-text (& s) i))))
      (set! i (+ i 1)))
    sum))

;; The borrow is read in place. Only loads are left of it, and no call.
(define (in-place [n : i64]) : i64
  (let
    [sum : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [o : Owner (Owner (+ (* i 3) 1))]
        [r (& o)]
        (set! sum (+ sum (* r.code i)))
        (cleanup-owner o))
      (set! i (+ i 1)))
    sum))

;; Checked array accesses: the loop gets a copy without the checks.
(define (checked [xs : (& (__tl_dyn-array i64))] [n : i64]) : i64
  (let
    [sum : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [o : Owner (Owner (+ (array-ref xs i) 1))]
        [r (& o)]
        (set! sum (+ (* sum 3) r.code))
        (set! sum (+ sum (array-ref xs i)))
        (cleanup-owner o))
      (set! i (+ i 1)))
    sum))

;; A flag of the first trip: that trip is split from the rest.
(define (first-trip [n : i64]) : i64
  (let
    [sum : i64 0]
    [first : bool true]
    [last : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [o : Owner (Owner (+ i 7))]
        (if first
          (set! sum (* 100 (far (& o) i)))
          (set! sum (+ sum (- (far (& o) i) last))))
        (set! last o.code)
        (set! first false)
        (cleanup-owner o))
      (set! i (+ i 1)))
    (+ sum last)))

;; A flag that no trip changes, and a value lent on both of its sides.
(define (flagged [xs : (&mut (__tl_dyn-array i64))] [flag : bool] [n : i64]) : i64
  (let
    [sum : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [o : Owner (Owner (* i i))]
        [r (& o)]
        (if flag
          (set! (array-ref xs (bit-and i 7)) (+ r.code 1))
          (set! sum (+ sum r.code)))
        (when flag (set! sum (+ sum (array-ref xs (bit-and i 7)))))
        (cleanup-owner o))
      (set! i (+ i 1)))
    sum))

;; The value is the same on every trip, the loop is copied around it.
(define (outside [n : i64] [a : i64]) : i64
  (let
    [o : Owner (Owner (+ a 4))]
    [sum : i64 0]
    [i : i64 0]
    (while (< i n)
      (set! sum (+ (* sum 2) (far (& o) i)))
      (set! i (+ i 1)))
    (cleanup-owner o)
    sum))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (for [i (iterator.range 0 8)]
      (set! (array-ref xs i) (+ i a)))
    (cond
      [(!= (all-trips a) 125) 1]
      [(!= (all-trips-wide a) 39) 2]
      [(!= (all-trips-text a) 3571) 3]
      [(!= (in-place (+ a 9)) 900) 4]
      [(!= (checked (& xs) (+ a 5)) 1450) 5]
      [(!= (first-trip (+ a 5)) 717) 6]
      [(!= (flagged (&mut xs) (> a 1) (+ a 6)) 91) 7]
      [(!= (flagged (&mut xs) (> a 0) (+ a 6)) 98) 8]
      [(!= (outside (+ a 3) a) 75) 9]
      [else 42])))