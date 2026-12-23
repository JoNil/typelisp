;; Self tail calls swap or replace parameters that are lent to a shared borrow
;; only after the last turn. Each borrow reads the last turn's value: an exit
;; that kept the address of the loop's own phi would read the other one.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)
(import stdlib.string)

(define (size [s : (& s str)] [n : i64]) : i64
  (if (> n 1000)
    (size s (- n 1))
    (string.string-length s)))

(define (text-of [n : i64]) : String
  (cond
    [(= (bit-and n 3) 0) "a"]
    [(= (bit-and n 3) 1) "bcd"]
    [(= (bit-and n 3) 2) "efghi"]
    [else "jklmnop"]))

(define (swap [s : String] [t : String] [n : i64]) : i64
  (if (> n 0)
    (swap t s (- n 1))
    (+ (* 10 (size (& s) n)) (size (& t) n))))

(define (swap-flag
  [xs : (&mut (__tl_dyn-array i64))]
  [flag : bool]
  [s : String]
  [t : String]
  [n : i64]) : i64
  (begin
    (when flag (set! (array-ref xs (bit-and n 7)) n))
    (when flag (set! (array-ref xs (bit-and n 3)) (+ n 1)))
    (if (> n 0)
      (swap-flag xs flag t s (- n 1))
      (+ (* 10 (size (& s) n)) (size (& t) n)))))

(define (keep-first [s : String] [t : String] [n : i64] [sum : i64]) : i64
  (if (> n 0)
    (keep-first s (text-of n) (- n 1) (+ sum n))
    (+ sum (+ (* 10 (size (& s) n)) (size (& t) n)))))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (cond
      [(!= (swap (text-of a) (text-of 2) (+ a 6)) 53) 1]
      [(!= (swap (text-of a) (text-of 2) (+ a 5)) 35) 2]
      [(!= (swap-flag (&mut xs) (> a 1) (text-of a) (text-of 2) (+ a 6)) 53) 3]
      [(!= (swap-flag (&mut xs) (> a 0) (text-of a) (text-of 2) (+ a 6)) 53) 4]
      [(!= (keep-first (text-of a) (text-of 2) (+ a 6) 0) 61) 5]
      [else 42])))