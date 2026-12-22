;; Signed addition wraps, so a running sum can pass the i64 maximum while its loop
;; still has trips left. LFTR must not test the sum in place of the counter
;; (#12428). The three bodies are the shapes that failed at -O2, -Os or both.
(import stdlib.io)
(import stdlib.iterator)

(define (branches [q0 : i64] [n : i64]) : i64
  (let
    [q : i64 q0]
    [i : i64 0]
    [s : i64 1]
    (while (< i n)
      (if (= (bit-and s 1) 1)
        (set! s (bit-xor (* s 7) q))
        (if (= (bit-and s 4) 4)
          (set! s (+ (* s 5) (/ q 3)))
          (set! s (- (* s 11) (/ q 7)))))
      (+= q 3)
      (+= i 1))
    s))

(define (nested [q0 : i64] [n : i64] [m : i64]) : i64
  (let
    [q : i64 q0]
    [i : i64 0]
    [s : i64 1]
    (while (< i n)
      (for [k (iterator.range 0 m)]
        (set! s (bit-xor (* s 7) (+ q k))))
      (+= q 3)
      (+= i 1))
    s))

(define (straight [q0 : i64] [n : i64]) : i64
  (let
    [q : i64 q0]
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (set! s (+ (* s 7) (bit-xor s q)))
      (+= q 3)
      (+= i 1))
    s))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [q0 : i64 (- 9223372036854775807 (+ a 5))]
    (cond
      [(!= (branches q0 10) -1756832768840857170) 1]
      [(!= (nested q0 10 (+ a 1)) -13862692808191879) 2]
      [(!= (straight q0 10) 9223372036298380316) 3]
      [else 42])))