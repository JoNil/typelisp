;; LFTR's end address is `base + n * stride`. The loop's bound says nothing about
;; the array: the loop leaves through a length test on another index, so `n * stride`
;; may wrap, and a wrapped end must not end the loop early (#12428).
(import stdlib.io)

(defstruct Pair
  (x i64)
  (y i64))

(define (sum [a : (& (Slice Pair))] [n : i64]) : i64
  (let
    [j : i64 0]
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (when (>= j (array-length a)) (break))
      (set! s (+ (* s 7) (array-ref a j).y))
      (+= j 2)
      (+= i 1))
    s))

(define (main) : i64
  (let
    [a : (Array Pair 5)
      (array (Pair 9 1) (Pair 9 2) (Pair 9 3) (Pair 9 4) (Pair 9 5))]
    [k : i64 (io.arg-count)]
    [wrap : i64 (shl k 59)]
    (cond
      [(!= (sum (& a) 2) 10) 1]
      [(!= (sum (& a) wrap) 75) 2]
      [(!= (sum (& a) (+ wrap 2)) 75) 3]
      [(!= (sum (& a) (- (shl k 58) 1)) 75) 4]
      [(!= (sum (& a) (- 9223372036854775807 (- k 1))) 75) 5]
      [(!= (sum (& a) (- 1 wrap)) 0) 6]
      [else 42])))