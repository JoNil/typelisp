;; Typed MIR shares identical abort stubs within a function: the inlined
;; `at` and `quot` checks of `twice` and `divs` repeat one source row with the
;; same operand staging. Each check must still report its own index, length,
;; dividend and divisor at that row, with the handler's exit code.
(import stdlib.io)
(import stdlib.string)

(define (at [a : (& (__tl_dyn-array i64))] [i : i64]) : i64
  (array-ref a i))

(define (quot [x : i64] [y : i64]) : i64
  (/ x y))

(define (twice [a : (&mut (__tl_dyn-array i64))] [i : i64] [k : i64])
  (:cold) : i64
  (let
    [x : i64 (at a i)]
    (set! (array-ref a 0) (+ x 1))
    (+ x (at a (+ i k)))))

(define (divs [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (let
    [q : i64 (quot x y)]
    (+ q (quot x (- y k)))))

(define (main) : i64
  (let
    [mode : i64 (string.>int (io.arg 1))]
    [a : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    (cond
      [(= mode 1) (twice (&mut a) 7 0)]
      [(= mode 2) (twice (&mut a) 1 5)]
      [(= mode 3) (divs 10 0 1)]
      [(= mode 4) (divs 10 2 2)]
      [else (- (+ (twice (&mut a) 1 1) (divs 12 6 4)) 8)])))