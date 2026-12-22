;; Frames a debugger stops in: leaf functions whose checks abort, functions
;; with an empty body, and one with several returns.
(import stdlib.io)

(define (pick [xs : (& (__tl_dyn-array i64))] [i : i64] [p : (& i64)] [k : i64]) : i64
  (+ (array-ref xs i) (+ (deref p) k)))

(define (divide [a : i64] [b : i64] [p : (& i64)]) : i64
  (+ (/ a b) (deref p)))

(define (noop)
  (:cold) : unit
  unit)

;; The unread f64 keeps the frame when optimized.
(define (skip [_x : f64])
  (:cold) : unit
  unit)

;; Three checks that can fail, each on a line of its own.
(define (late [xs : (& (__tl_dyn-array i64))] [i : i64] [d : i64] [n : i64]) : i64
  (let
    [a : i64 (array-ref xs i)]
    [b : i64 (/ (+ a 9) d)]
    [c : i64 (shl b n)]
    (+ a b c)))

;; The call gives it a frame of its own, whatever leaf functions do.
(define (several [x : i64] [y : i64]) : i64
  (noop)
  (when (> x y) (return (- x y)))
  (when (= x y) (return 0))
  (+ x (* y 3)))

(define (main) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [bias : i64 5]
    [mode : i64 (io.arg-count)]
    (noop)
    (skip 1.5)
    (when (= mode 2) (return (pick (& xs) 92 (& bias) 63)))
    (when (= mode 3) (return (divide 71 (- mode 3) (& bias))))
    (when (= mode 4) (return (late (& xs) 92 7 1)))
    (when (= mode 5) (return (late (& xs) 0 0 1)))
    (when (= mode 6) (return (late (& xs) 0 7 64)))
    (when (= mode 7) (return (late (& xs) 0 7 1)))
    (- (+ (several 1 2) (several 2 1) (several 2 2)) 8)))