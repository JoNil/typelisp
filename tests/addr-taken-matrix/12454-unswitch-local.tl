;; #12454: a local defined before the loop. The loop reads `x` by name and
;; writes it through the pointer; an unswitched copy has to see each write.
;; Expected exit 36 at --opt-level 0, 1, 2 and s.
(import stdlib.io)

(define (sum
  [xs : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [flag : bool]
  [q : i64]) : i64
  (let
    [i : i64 0]
    [t : i64 0]
    [x : i64 (+ q 2)]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of x))]
    (while (< i n)
      (when flag (set! (array-ref xs i) t))
      (set! t (+ t x))
      (unsafe
        (ptr-write! p (+ i 10)))
      (when flag (set! (array-ref xs i) i))
      (set! i (+ i 1)))
    t))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (sum (&mut xs) (+ a 3) (> a 1) a)))