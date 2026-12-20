(import stdlib.io)
(import stdlib.string)

;; Safe TypeLisp regression test for bounds_group AddrOf soundness (#12288).
;; Copying an i64 parameter before `(replace! param ...)` leaves an
;; address-taken parameter with no IR def; bounds_group must not walk across
;; the copy onto the mutated parameter.
(define (probe-m1-skip [arr : (& (Array i64 8))] [init-x : i64]) : i64
  (let
    [a : i64 init-x]
    [b : i64 (+ a 1)]
    [_ : i64 (replace! init-x 0)]
    (+ (array-ref arr a) (array-ref arr b))))

(define (probe-m1-false-trap [arr : (& (Array i64 8))] [init-x : i64]) : i64
  (let
    [a : i64 init-x]
    [b : i64 (+ a 1)]
    [_ : i64 (replace! init-x 9)]
    (+ (array-ref arr a) (array-ref arr b))))

(define (probe-m0-skip [s : (& (Slice i64))] [init-x : i64] [trips : i64]) : i64
  (let
    [i : i64 0]
    [acc : i64 0]
    (while (< i trips)
      (let
        [a : i64 init-x]
        [b : i64 (+ a 1)]
        [_ : i64 (replace! init-x 0)]
        (+= acc (array-ref s a))
        (+= acc (array-ref s b)))
      (+= i 1))
    acc))

(define (main) : i64
  (let
    [arr : (Array i64 8) (array 10 20 30 40 50 60 70 80)]
    [mode : i64 (string.>int (io.arg 1))]
    [v : i64 (string.>int (io.arg 2))]
    [len : i64 (string.>int (io.arg 3))]
    (cond
      [(= mode 0) (probe-m1-skip (& arr) v)]
      [(= mode 1) (probe-m1-false-trap (& arr) v)]
      [else (probe-m0-skip (slice-view arr 0 len) v 1)])))