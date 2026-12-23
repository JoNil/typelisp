;; #12549: a loop that writes an address-taken value only through the pointer,
;; and a way out that reads the value by name. In `parameter` the loop
;; unswitches on `flag`, and the way out of each copy has to read the last
;; write, not a copy of `q` made before the loop. In `counter` the value is the
;; loop's own counter, and the pointer read after the loop has to see its last
;; value too.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)

(define (parameter
  [xs : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [flag : bool]
  [q : i64]) : i64
  (let
    [i : i64 0]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of q))]
    (while (< i n)
      (when flag (set! (array-ref xs (bit-and i 7)) n))
      (unsafe
        (ptr-write! p (+ i 10)))
      (when flag (set! (array-ref xs (bit-and i 3)) i))
      (set! i (+ i 1)))
    q))

(define (counter [n : i64]) : i64
  (let
    [i : i64 0]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of i))]
    (while (< i n)
      (set! i (+ i 1)))
    (+
      (* 10 i)
      (unsafe
        (ptr-read p)))))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (cond
      [(!= (parameter (&mut xs) (+ a 3) (> a 1) a) 13) 1]
      [(!= (parameter (&mut xs) (+ a 3) (> a 0) a) 13) 2]
      [(!= (parameter (&mut xs) (- a 1) (> a 1) a) 1) 3]
      [(!= (parameter (&mut xs) (- a 1) (> a 0) a) 1) 4]
      [(!= (counter (+ a 4)) 55) 5]
      [(!= (counter (- a 1)) 0) 6]
      [else 42])))