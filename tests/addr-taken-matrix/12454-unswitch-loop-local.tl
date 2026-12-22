;; #12454: a local defined in the loop. Its address is taken on the way out of
;; the loop only, so an unswitched copy that renamed `x` would leave the
;; pointer at a variable the copy never set.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)

(define (find
  [xs : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [flag : bool]
  [q : i64]) : i64
  (let
    [i : i64 0]
    (while (< i n)
      (when flag (set! (array-ref xs i) q))
      (let
        [x : i64 (+ (* i 7) q)]
        (when
          (> x 20)
          (let
            [p : (MutPtr i64)
              (unsafe
                (ptr-addr-of x))]
            (unsafe
              (ptr-write! p (+ (ptr-read p) 20)))
            (return
              (unsafe
                (ptr-read p))))))
      (when flag (set! (array-ref xs i) i))
      (set! i (+ i 1)))
    0))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (find (&mut xs) (+ a 6) (> a 1) a)))