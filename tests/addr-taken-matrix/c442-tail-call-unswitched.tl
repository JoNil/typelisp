;; A self tail call gives a lent parameter a new value on each turn, and the
;; inner loop unswitches on a flag. The borrow on the way out names the last
;; value: an exit that kept the address of the loop's own phi would read the
;; value of another turn. `kept` also keeps its first counter.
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

(define (outer
  [xs : (&mut (__tl_dyn-array i64))]
  [flag : bool]
  [s : String]
  [n : i64]
  [sum : i64]) : i64
  (if (> n 0)
    (let
      [i : i64 0]
      [t : i64 sum]
      (while (< i 4)
        (when flag (set! (array-ref xs (bit-and i 7)) t))
        (set! t (+ t n))
        (when flag (set! (array-ref xs (bit-and i 3)) i))
        (set! i (+ i 1)))
      (outer xs flag (text-of n) (- n 1) t))
    (+ sum (* 1000 (size (& s) n)))))

(define (kept [s : String] [n : i64] [x : i64] [later : bool] [seen : i64]) : i64
  (if (> n 0)
    (let
      [y : i64
        (if later
          x
          n)]
      (kept s (- n 1) y true (+ (* seen 10) y)))
    (+ seen (size (& s) n))))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (cond
      [(!= (outer (&mut xs) (> a 1) (text-of a) (+ a 5) 0) 3084) 1]
      [(!= (outer (&mut xs) (> a 0) (text-of a) (+ a 5) 0) 3084) 2]
      [(!= (kept (text-of a) (+ a 3) 0 false 0) 4447) 3]
      [else 42])))