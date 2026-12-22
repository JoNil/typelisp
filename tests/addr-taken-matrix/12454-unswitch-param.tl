;; #12454: `licm_unswitch` copied the address-taken parameter `q` once for its
;; false clone, so the clone missed the stores through the pointer.
;; Expected exit 34 at --opt-level 0, 1, 2 and s (opt2 exited 4).
(import stdlib.io)

(define (sum
  [xs : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [flag : bool]
  [q : i64]) : i64
  (let
    [i : i64 0]
    [t : i64 0]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of q))]
    (while (< i n)
      (when flag (set! (array-ref xs i) t))
      (set! t (+ t q))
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