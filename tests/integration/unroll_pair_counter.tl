;; A loop unrolled by two runs two copies of its body per trip. Every read of
;; the index in the second copy is one step past the first copy's (#11745):
;; the arms of a conditional value, values carried to the next trip, and the
;; index or its successor read in the body or after the loop.
(import stdlib.io)
(import stdlib.iterator)

(define failures : i64
  0)

(define (same [id : i64] [actual : i64] [expected : i64]) : unit
  (unless
    (= actual expected)
    (set! failures (+ failures 1))
    (io.print "case {}: got {}, expected {}\n" id actual expected)))

;; The eight elements as decimal digits, first element first.
(define (digits [a : (& (Array i64 8))]) : i64
  (let
    [sum : i64 0]
    (for [k (iterator.range 0 8)]
      (set! sum (+ (* sum 10) (array-ref a k))))
    sum))

(define (true-arm [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 0]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          w
          x))
      (set! w (+ w 1)))
    (digits (& a))))

(define (false-arm [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 0]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          x
          w))
      (set! w (+ w 1)))
    (digits (& a))))

(define (both-arms [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 0]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          w
          (+ w 1)))
      (set! w (+ w 1)))
    (digits (& a))))

(define (nested [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 0]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          (if (< x 3)
            w
            y)
          (if (< y 3)
            x
            w)))
      (set! w (+ w 1)))
    (digits (& a))))

(define (stride-two [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 0]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          w
          x))
      (set! w (+ w 2)))
    (digits (& a))))

(define (stride-three [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 1]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          x
          w))
      (set! w (+ w 3)))
    (digits (& a))))

(define (count-down [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 (- n 1)]
    (while (>= w 0)
      (set!
        (array-ref a w)
        (if (< x y)
          w
          x))
      (set! w (- w 1)))
    (digits (& a))))

;; `next` carries the index's successor into the following trip.
(define (carried-next [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 0]
    [next : i64 7]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          next
          x))
      (set! next (+ w 1))
      (set! w (+ w 1)))
    (+ (* (digits (& a)) 10) next)))

(define (carried-previous [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 0]
    [previous : i64 7]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          previous
          w))
      (set! previous w)
      (set! w (+ w 1)))
    (+ (* (digits (& a)) 10) previous)))

(define (two-carried [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 0]
    [previous : i64 7]
    [total : i64 0]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          previous
          x))
      (set!
        total
        (+
          total
          (if (< x y)
            w
            1)))
      (set! previous w)
      (set! w (+ w 1)))
    (+ (* (digits (& a)) 100) total)))

(define (last-index [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i64 0]
    [last : i64 9]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          5
          x))
      (set! last w)
      (set! w (+ w 1)))
    (+ (* (digits (& a)) 100) (+ (* last 10) w))))

;; The successor stored in the same block that steps the index.
(define (stored-next [x : i64] [y : i64] [n : i64]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [b : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    [w : i64 0]
    (while (< w n)
      (set!
        (array-ref a w)
        (if (< x y)
          5
          x))
      (set! (array-ref b w) (+ w 1))
      (set! w (+ w 1)))
    (+ (* (digits (& a)) 100000000) (digits (& b)))))

(define (index-i32 [x : i32] [y : i32] [n : i32]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : i32 0]
    (while (< w n)
      (set!
        (array-ref a (cast w : i64))
        (cast
          (if (< x y)
            w
            x)
          : i64))
      (set! w (+ w 1)))
    (digits (& a))))

(define (index-u8 [x : u8] [y : u8] [n : u8]) : i64
  (let
    [a : (Array i64 8) (array 9 9 9 9 9 9 9 9)]
    [w : u8 0]
    (while (< w n)
      (set!
        (array-ref a (cast w : i64))
        (cast
          (if (< x y)
            x
            w)
          : i64))
      (set! w (+ w 1)))
    (digits (& a))))

(define (main) : i64
  (let
    ;; 1, unknown to the optimizer.
    [one : i64 (io.arg-count)]
    (same 10 (true-arm one 5 0) 99999999)
    (same 11 (true-arm one 5 1) 9999999)
    (same 12 (true-arm one 5 5) 1234999)
    (same 13 (true-arm one 5 6) 1234599)
    (same 14 (true-arm one 0 5) 11111999)
    (same 20 (false-arm one 0 5) 1234999)
    (same 21 (false-arm one 0 8) 1234567)
    (same 30 (both-arms one 5 5) 1234999)
    (same 31 (both-arms one 5 6) 1234599)
    (same 32 (both-arms one 0 5) 12345999)
    (same 33 (both-arms one 0 6) 12345699)
    (same 40 (nested one 5 7) 1234569)
    (same 41 (nested (+ one 5) 4 6) 1234599)
    (same 42 (nested (+ one 3) 5 4) 55559999)
    (same 50 (stride-two one 5 5) 9294999)
    (same 51 (stride-two one 5 8) 9294969)
    (same 52 (stride-three one 0 8) 91994997)
    (same 60 (count-down one 5 5) 1234999)
    (same 61 (count-down one 5 8) 1234567)
    (same 70 (carried-next one 5 5) 712349995)
    (same 71 (carried-next one 5 6) 712345996)
    (same 72 (carried-previous one 5 5) 701239994)
    (same 73 (carried-previous one 5 6) 701234995)
    (same 74 (carried-previous one 0 5) 12349994)
    (same 75 (two-carried one 5 5) 7012399910)
    (same 76 (two-carried one 5 6) 7012349915)
    (same 80 (last-index one 5 5) 5555599945)
    (same 81 (last-index one 5 6) 5555559956)
    (same 82 (last-index one 5 1) 5999999901)
    (same 90 (stored-next one 5 5) 5555599912345000)
    (same 91 (stored-next one 5 6) 5555559912345600)
    (same 100 (index-i32 (cast one : i32) 5 5) 1234999)
    (same 101 (index-i32 (cast one : i32) 5 8) 1234567)
    (same 110 (index-u8 (cast one : u8) 0 5) 1234999)
    (same 111 (index-u8 (cast one : u8) 0 6) 1234599)
    (if (= failures 0)
      42
      1)))