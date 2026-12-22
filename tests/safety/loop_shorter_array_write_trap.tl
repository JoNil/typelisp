(import stdlib.io)
(import stdlib.iterator)

;: SPEC safe-code contract: a loop that replaces its array with a shorter one
;: traps on the first write past it (#12446).
(defstruct Holder
  (arr (__tl_dyn-array i64)))

(define (walk [h : (&mut Holder)] [n : i64] [cut : i64]) : i64
  (let
    [sp : i64 0]
    [k : i64 0]
    [s : i64 0]
    (while (< k n)
      (when (= k cut) (set! h.arr (__tl_make-array i64 3)))
      (let
        [len : i64 (array-length h.arr)]
        (when
          (> len 0)
          (set! (array-ref h.arr sp) 7777)
          (when
            (< k (- cut 1))
            (set! s (+ s (array-ref h.arr (+ sp 1))))
            (+= sp 1))))
      (+= k 1))
    s))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [h : Holder (Holder (__tl_make-array i64 (+ a 63)))]
    (for [i (iterator.range 0 (+ a 63))]
      (set! (array-ref h.arr i) (+ i 5)))
    (io.println "{}" (walk (&mut h) (+ a 9) (+ a 19)))
    (io.println "{}" (walk (&mut h) (+ a 30) (+ a 19)))
    0))