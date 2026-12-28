;; Float `+ - * /` give the IEEE-754 result rounded once to the operand type
;; (SPEC 5.4), whether an operand is a variable or a constant: no
;; reassociation, no `x + 0`, `x * 0`, `x - x` or `x / x` fold, no `f32`
;; arithmetic at `f64` precision. Exits 42, or prints the first wrong check.
(import stdlib.io)
(import stdlib.math)

(define wrong : i64
  0)

(define (expect [id : i64] [got : i64] [want : i64])
  (:cold) : unit
  (when
    (!= got want)
    (io.print-format "check {}: got {} want {}\n" id got want)
    (set! wrong 1)))

(define (d [id : i64] [x : f64] [want : f64])
  (:cold) : unit
  (expect
    id
    (cast (math.f64-to-bits x) : i64)
    (cast (math.f64-to-bits want) : i64)))

(define (s [id : i64] [x : f32] [want : f32])
  (:cold) : unit
  (expect
    id
    (cast (math.f32-to-bits x) : i64)
    (cast (math.f32-to-bits want) : i64)))

(define (nan [id : i64] [x : f64])
  (:cold) : unit
  (expect
    id
    (if (!= x x)
      1
      0)
    1))

(define (nan32 [id : i64] [x : f32])
  (:cold) : unit
  (expect
    id
    (if (!= x x)
      1
      0)
    1))

(define (check-f64
  [zero : f64]
  [one : f64]
  [big : f64]
  [tenth : f64]
  [inf : f64]
  [q : f64])
  (:cold) : unit
  (let
    [minus-zero : f64 (neg zero)]
    ;; Reassociation: 2^53 + 1 rounds back to 2^53.
    (d 1 (- (+ big one) big) 0.0)
    (d 2 (+ (+ big 1.0) 1.0) 9007199254740992.0)
    (d 3 (+ (- tenth big) big) 0.0)
    (nan 4 (- (+ one inf) inf))
    (d 5 (* (* big inf) zero) (* inf zero))
    (nan 6 (+ (* inf one) (* inf (- one 3.0))))
    ;; Zeros keep IEEE signs.
    (d 10 (+ minus-zero 0.0) 0.0)
    (d 11 (+ minus-zero minus-zero) (neg 0.0))
    (d 12 (- minus-zero 0.0) (neg 0.0))
    (d 13 (- 0.0 zero) 0.0)
    (d 14 (* (neg one) 0.0) (neg 0.0))
    (d 15 (- one one) 0.0)
    ;; No fold of a special operand.
    (nan 20 (* inf 0.0))
    (nan 21 (* q 0.0))
    (nan 22 (- inf inf))
    (nan 23 (/ inf inf))
    (nan 24 (/ zero zero))
    (nan 25 (- q q))
    (nan 26 (+ q 0.0))
    ;; Division by zero does not trap.
    (d 30 (/ one zero) (math.f64-positive-infinity))
    (d 31 (/ one minus-zero) (math.f64-negative-infinity))
    (d 32 (/ (neg one) 0.0) (math.f64-negative-infinity))
    ;; Constant operands round like variables, and `x * k / k` is not `x`.
    (d 40 (* tenth 3.0) 0.30000000000000004)
    (d 41 (* 0.1 3.0) 0.30000000000000004)
    (d 42 (/ (* tenth 3.0) 3.0) 0.10000000000000002)
    (d 43 (/ tenth 8.0) 0.0125)))

(define (check-f32
  [zero : f32]
  [one : f32]
  [big : f32]
  [tenth : f32]
  [inf : f32])
  (:cold) : unit
  (let
    [minus-zero : f32 (neg zero)]
    ;; 2^24 + 1 is exact in f64, but not in f32.
    (s 101 (- (+ big one) big) 0.0)
    (s 102 (+ (+ big 1.0) 1.0) 16777216.0)
    (s 103 (- (+ (ann 16777216.0 : f32) 1.0) 16777216.0) 0.0)
    (s 104 (+ (- tenth big) big) 0.0)
    (nan32 105 (- (+ one inf) inf))
    (s 110 (+ minus-zero 0.0) 0.0)
    (s 111 (- minus-zero 0.0) (neg 0.0))
    (s 112 (* (neg one) 0.0) (neg 0.0))
    (nan32 120 (* inf 0.0))
    (nan32 121 (- inf inf))
    (nan32 122 (/ inf inf))
    (nan32 123 (/ zero zero))
    (s 130 (/ one zero) (math.f32-positive-infinity))
    (s 131 (/ (neg one) zero) (math.f32-negative-infinity))
    ;; 0.1f * 3 and 1 / 3 round once, from the f32 operands.
    (expect 140 (cast (math.f32-to-bits (* tenth 3.0)) : i64) 0x3e99999a)
    (expect
      141
      (cast (math.f32-to-bits (* (ann 0.1 : f32) 3.0)) : i64)
      0x3e99999a)
    (expect 142 (cast (math.f32-to-bits (/ one 3.0)) : i64) 0x3eaaaaab)))

(define (main) : i64
  (let
    [f : (Array f64 4) (array 0.0 1.0 9007199254740992.0 0.1)]
    [g : (Array f32 4) (array 0.0 1.0 16777216.0 0.1)]
    (check-f64
      (array-ref f 0)
      (array-ref f 1)
      (array-ref f 2)
      (array-ref f 3)
      (math.f64-positive-infinity)
      (math.f64-quiet-nan))
    (check-f32
      (array-ref g 0)
      (array-ref g 1)
      (array-ref g 2)
      (array-ref g 3)
      (math.f32-positive-infinity))
    (if (= wrong 0)
      42
      1)))