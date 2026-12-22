(import stdlib.io)
(import stdlib.iterator)

;: SPEC safe-code contract: a loop that switches to a shorter array traps on the
;: first read past it, whatever the longer one allowed (#12446).
(define (walk
  [xs : (& a (__tl_dyn-array i64))]
  [ys : (& a (__tl_dyn-array i64))]
  [n : i64]
  [cut : i64]) : i64
  (let
    [sp : i64 0]
    [k : i64 0]
    [s : i64 0]
    (while (< k n)
      (let
        [cur : (& a (__tl_dyn-array i64))
          (if (< k cut)
            xs
            ys)]
        [len : i64 (array-length cur)]
        (when
          (> len 0)
          (set! s (+ (* s 3) (array-ref cur sp)))
          (when
            (< k (- cut 1))
            (set! s (+ s (array-ref cur (+ sp 1))))
            (+= sp 1))))
      (+= k 1))
    s))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 (+ a 63))]
    [ys : (__tl_dyn-array i64) (__tl_make-array i64 (+ a 2))]
    (for [i (iterator.range 0 (+ a 63))]
      (set! (array-ref xs i) (+ i 5)))
    (for [i (iterator.range 0 (+ a 2))]
      (set! (array-ref ys i) (+ i 70)))
    (io.println "{}" (walk (& xs) (& ys) (+ a 9) (+ a 19)))
    (io.println "{}" (walk (& xs) (& ys) (+ a 30) (+ a 19)))
    0))