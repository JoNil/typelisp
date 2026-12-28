;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; A local that starts as a global, and a second local that starts as the first: both
;; must keep the value, whatever is written to the other or to the global. The exit is
;; the number of the first wrong function. (C442 PR 5)
(import stdlib.io)
(import stdlib.iterator)

(defstruct Pair
  (a i64)
  (b i64))

(defenum Shape
  (Dot)
  (Line i64)
  (Box2 i64 i64))

(define g : i64
  5)
(define h : i64
  6)
(define gu : u64
  7)
(define gd : f64
  5.0)
(define gf : f32
  5.0)
(define gi : i32
  5)
(define gb : u8
  5)
(define gt : bool
  true)
(define gp : Pair
  (Pair 5 6))
(define gs : Shape
  (Shape.Box2 5 6))

(define (id [x : i64])
  (:cold) : i64
  x)

(define (set-g! [v : i64])
  (:cold) : unit
  (set! g v))

(define (same-let [n : i64])
  (:cold) : i64
  (let
    [x g]
    [y x]
    (+ (* x n) y)))

(define (nested [n : i64])
  (:cold) : i64
  ;; lint-allow: nested-let
  (let
    [x : i64 g]
    (let
      [y : i64 x]
      (+ (* x n) y))))

(define (second-changes [n : i64])
  (:cold) : i64
  (let
    [x g]
    [y x]
    (set! y (+ y n))
    (+ (* x 10) y)))

(define (first-changes [n : i64])
  (:cold) : i64
  (let
    [x g]
    [y x]
    (set! x (+ x n))
    (+ (* x 10) y)))

(define (inside-operand [n : i64])
  (:cold) : i64
  (let
    [x g]
    (+
      n
      (let
        [y x]
        (+ y 1))
      x)))

(define (inside-condition [n : i64])
  (:cold) : i64
  (let
    [x g]
    (if (=
      x
      (let
        [_y x]
        g))
      x
      n)))

(define (loop-variable [_n : i64])
  (:cold) : i64
  (let
    [i g]
    [s i]
    (while (< i 8)
      (+= i 1))
    (+ (* s 10) i)))

(define (two-loop-variables [_n : i64])
  (:cold) : i64
  (let
    [i g]
    [s i]
    [k : i64 0]
    (while (< i 8)
      (+= i 1)
      (+= k 1))
    (+ (* s 10) k)))

(define (branch-changes [n : i64])
  (:cold) : i64
  (let
    [x g]
    [y x]
    [k : i64 0]
    (when (> n 3) (set! k 2))
    (when (> n 100) (set! x 1))
    (+ (* x 10) y k)))

(define (global-changes [n : i64])
  (:cold) : i64
  (let
    [x g]
    [y x]
    (set! g n)
    (let
      [z g]
      [w z]
      (set! g 5)
      (+ (* x 1000) (* y 100) (* z 10) w))))

(define (call-changes [n : i64])
  (:cold) : i64
  (let
    [x g]
    [y x]
    (set-g! n)
    (let
      [z y]
      (set-g! 5)
      (+ (* x 100) (* y 10) z))))

(define (four-names [_n : i64])
  (:cold) : i64
  (let
    [a g]
    [b a]
    [c b]
    ;; lint-allow: unused-assignment
    [d c]
    (set! b 1)
    (set! d 2)
    (+ (* a 1000) (* b 100) (* c 10) d)))

(define (two-globals [_n : i64])
  (:cold) : i64
  (let
    [a g]
    [b h]
    [c a]
    [d b]
    (+ (* a 1000) (* b 100) (* c 10) d)))

(define (range-bound [n : i64])
  (:cold) : i64
  (let
    [lo g]
    [at lo]
    [sum : i64 0]
    (for [i (iterator.range at n)]
      (+= sum i))
    (+ (* lo 100) sum)))

(define (lambda-keeps [n : i64])
  (:cold) : i64
  (let
    [x g]
    [y x]
    [f
      (lambda ([k : i64]) : i64
        (+ (* y 10) k))]
    (+ (* x 100) (f n))))

(define (matched [n : i64])
  (:cold) : i64
  (match g
    [0 1]
    [x
      (let
        [y x]
        (+ (* x n) y))]))

(define (matched-parts [_n : i64])
  (:cold) : i64
  (match gs
    [(Shape.Dot) 0]
    [(Shape.Line x) x]
    [(Shape.Box2 x y)
      (let
        [z x]
        [w y]
        (+ (* x 1000) (* y 100) (* z 10) w))]))

(define (field [_n : i64])
  (:cold) : i64
  (let
    [x gp.a]
    [y x]
    [z gp.b]
    [w z]
    (set! gp.a 1)
    (set! gp.b 2)
    (let
      [r (+ (* x 1000) (* y 100) (* z 10) w)]
      (set! gp.a 5)
      (set! gp.b 6)
      r)))

(define (as-u64 [n : i64])
  (:cold) : i64
  (let
    [x gu]
    [y x]
    (cast (+ (* x (cast n : u64)) y) : i64)))

(define (as-f64 [n : f64])
  (:cold) : i64
  (let
    [x gd]
    [y x]
    (cast (+ (* x n) y) : i64)))

(define (as-f32 [n : f32])
  (:cold) : i64
  (let
    [x gf]
    [y x]
    (cast (+ (* x n) y) : i64)))

(define (as-i32 [n : i32])
  (:cold) : i64
  (let
    [x gi]
    [y x]
    (cast (+ (* x n) y) : i64)))

(define (as-u8 [n : u8])
  (:cold) : i64
  (let
    [x gb]
    [y x]
    (cast (+ (* x n) y) : i64)))

(define (as-bool [n : i64])
  (:cold) : i64
  (let
    [x gt]
    [y x]
    (+
      (if x
        n
        0)
      (if y
        1
        0))))

(define (main) : i64
  (let
    [n : i64 (id 9)]
    [got
      (array
        (same-let n)
        (nested n)
        (second-changes n)
        (first-changes n)
        (inside-operand n)
        (inside-condition n)
        (loop-variable n)
        (two-loop-variables n)
        (branch-changes n)
        (global-changes n)
        (call-changes n)
        (four-names n)
        (two-globals n)
        (range-bound n)
        (lambda-keeps n)
        (matched n)
        (matched-parts n)
        (field n)
        (as-u64 n)
        (as-f64 9.0)
        (as-f32 9.0)
        (as-i32 9)
        (as-u8 9)
        (as-bool n))]
    [want
      (array
        (ann 50 : i64)
        50
        64
        145
        20
        5
        58
        53
        57
        5599
        555
        5152
        5656
        526
        559
        50
        5656
        5566
        70
        50
        50
        50
        50
        10)]
    (for [at (iterator.range 0 24)]
      (when
        (!= (array-ref got at) (array-ref want at))
        (io.println
          "function {}: {} for {}"
          (+ at 1)
          (array-ref got at)
          (array-ref want at))
        (return (+ at 1))))
    42))