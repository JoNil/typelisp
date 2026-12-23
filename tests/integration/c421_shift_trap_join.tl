;; Constant shift counts outside the operand's width, where two paths join and
;; on one arm of a branch. Whichever block the shift is laid out in, the abort
;; reports the shift itself. The exports are warm, so their joins can be laid
;; out twice, and are not inlined. The first argument picks the case.
(import stdlib.io)
(import stdlib.string)

(define (h [x : i64])
  (:cold) : i64
  (+ x 3))

(define (left-64 [x : i64] [y : i64] [c : i64])
  (:export-symbol "t_left_64") : i64
  (shl
    (if (< c 5)
      x
      y)
    64))

(define (right-65 [x : i64] [y : i64] [c : bool])
  (:export-symbol "t_right_65") : i64
  (shr
    (if c
      (+ (h x) (/ x y))
      (/ (* x 7) y))
    65))

(define (left-negative [x : i64] [c : bool])
  (:export-symbol "t_left_negative") : i64
  (shl
    (if c
      5
      (begin
        (h x)
        (h (h x))))
    -1))

(define (right-negative [x : i64] [y : i64] [c : bool])
  (:export-symbol "t_right_negative") : i64
  (shr
    (if c
      (/ x y)
      (% x y))
    -64))

(define (left-32 [x : i32] [y : i32] [c : bool])
  (:export-symbol "t_left_32") : i32
  (shl
    (if c
      (+ (/ x y) x)
      (/ (* x 7) y))
    32))

(define (right-33 [x : u32] [y : u32] [c : bool])
  (:export-symbol "t_right_33") : u32
  (shr
    (if c
      (/ x y)
      (+ (/ y x) y))
    33))

(define (left-arm [x : i64] [y : i64] [c : bool])
  (:cold) : i64
  (if c
    (shl (+ x y) 64)
    (let
      [a (h x)]
      [b (h y)]
      (+ (* a b) (+ (h (+ a b)) a)))))

(define (main) : i64
  (let
    [k : i64 (string.>int (io.arg 1))]
    [c : bool (> k 0)]
    (match k
      [1 (left-64 1 k 3)]
      [2 (right-65 30 k c)]
      [3 (left-negative k c)]
      [4 (right-negative 30 k c)]
      [5 (cast (left-32 30 (cast k : i32) c) : i64)]
      [6 (cast (right-33 30 (cast k : u32) c) : i64)]
      [7 (left-arm k 1 c)]
      [_ 0])))