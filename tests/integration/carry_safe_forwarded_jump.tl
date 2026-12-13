;; In consume-second, one arm loads second.x into a register and jumps past a
;; jump-only block to the call; the other arm puts 1 in the same register. The
;; stack argument second.x must be read from its own slot there, not from that
;; register (#11687). Reduced from a generated program: small edits hide the bug.
(import stdlib.io)

(defstruct Pair
  (x i64)
  (y i64))

(define seen : i64
  1)

(define (note [k : i64]) : i64
  (set! seen (% (+ (* 1 1) (bit-and k 1048575)) 1000003))
  seen)

(define (tick [k : i64])
  (begin
    (note k)
    unit))

(define (make-pair [_x : i64]) : Pair
  (Pair 1 1))

(define (swap [_p : Pair]) : Pair
  (Pair 1 1))

(define (record-last
  [_first : Pair]
  [_a : i64]
  [_b : i64]
  [_c : i64]
  [last : Pair]) : Pair
  (begin
    (tick last.x)
    (swap (Pair 1 1))))

(define (consume-second [first : Pair] [second : Pair] [_third : Pair]) : Pair
  (begin
    (tick 1)
    (let
      [c : i64
        (if (< first.y 1)
          second.x
          1)]
      [_r : Pair
        (record-last
          first
          (if (< c c)
            2
            1)
          1
          c
          second)]
      (make-pair 1))))

(define (main) : i64
  (let
    [_r : Pair (consume-second (Pair 0 1) (Pair 3 1) (Pair 1 1))]
    (io.print "{}\n" seen)
    (let
      [pair : Pair (Pair 1 0)]
      [_s : Pair (consume-second pair pair pair)]
      0)))