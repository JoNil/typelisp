;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; A global stored on one of two paths is not known where the paths join: a read
;; after the join reads the cell, not the value one arm stored. Each function has
;; a twin that reads the cell through its address, `load &@cell`.
(import stdlib.comptime)
(import stdlib.io)

(defmacro (rd [g : comptime.Expr]) : i64
  `(unsafe
    (ptr-read (ptr-addr-of ,g))))

(define cell : i64
  1)
(define flag : bool
  false)

(define (one-arm [n : i64]) : i64
  (set! cell n)
  (if (> n 3)
    (set! cell 100)
    unit)
  cell)

(define (one-arm-load [n : i64]) : i64
  (set! cell n)
  (if (> n 3)
    (set! cell 100)
    unit)
  (rd cell))

(define (flags [n : i64]) : i64
  (set! flag false)
  (if (> n 3)
    (set! flag true)
    unit)
  (if flag
    1
    0))

(define (flags-load [n : i64]) : i64
  (set! flag false)
  (if (> n 3)
    (set! flag true)
    unit)
  (if (unsafe
    (ptr-read (ptr-addr-of flag)))
    1
    0))

(define (in-loop [n : i64]) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (set! cell 5)
    (while (< i n)
      (set! s (+ (* s 3) cell))
      (if (= (bit-and i 1) 1)
        (set! cell (+ i 10))
        unit)
      (set! i (+ i 1)))
    (+ s cell)))

(define (in-loop-load [n : i64]) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (set! cell 5)
    (while (< i n)
      (set! s (+ (* s 3) (rd cell)))
      (if (= (bit-and i 1) 1)
        (set! cell (+ i 10))
        unit)
      (set! i (+ i 1)))
    (+ s (rd cell))))

(define (main) : i64
  (let
    [n : i64 (io.arg-count)]
    (if (and
      (= (one-arm n) 1)
      (= (one-arm (+ n 5)) 100)
      (= (one-arm-load n) 1)
      (= (one-arm-load (+ n 5)) 100)
      (= (flags n) 0)
      (= (flags (+ n 5)) 1)
      (= (flags-load n) 0)
      (= (flags-load (+ n 5)) 1)
      (= (in-loop (+ n 6)) 6234)
      (= (in-loop-load (+ n 6)) 6234))
      42
      1)))