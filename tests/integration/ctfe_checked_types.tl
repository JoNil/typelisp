;; A comptime body is checked as run-time code and evaluated at the integer
;; types the checker gives it (#11846, #11942). Each row checks the comptime
;; value, the same expression at run time and the expected value; any
;; disagreement prints the row and fails the exit.
(import stdlib.io)

(defmacro (agree [label : Expr] [want : Expr] [e : Expr]) : Expr
  `(let
    [ct : i64 (comptime (cast ,e : i64))]
    [rt : i64 (cast ,e : i64)]
    (if (and (= ct ,want) (= rt ,want))
      0
      (begin
        (io.print "{}: comptime {} run {}\n" ,label ct rt)
        1))))

(defmacro (ct [x : Expr]) : Expr
  `(comptime ,x))

(define (main) : i64
  (let
    [mismatches : i64
      (+
        (agree
          "count nested comptime"
          -2147483648
          (+ (shl (+ 1 0) (comptime 31)) 0))
        (agree
          "count nested comptime, if left"
          -2147483648
          (+
            (shl
              (if true
                1
                2)
              (comptime 31))
            0))
        (agree
          "count nested annotated comptime"
          -2147483648
          (+ (shl (+ 1 0) (comptime (ann 31 : i32))) 0))
        (agree
          "count nested comptime, bit-not left"
          -2147483648
          (+ (shl (bit-not 0) (comptime 31)) 0))
        (agree
          "shr count nested comptime"
          -1
          (+ (shr (- 0 1) (comptime (ann 31 : i32))) 0))
        (agree "count macro comptime" -2147483648 (+ (shl (+ 1 0) (ct 31)) 0))
        (agree
          "bit-or of shift"
          -2147483648
          (bit-or (shl (+ 1 0) (comptime 31)) 0))
        (agree
          "i64 context"
          2147483648
          (ann (+ (shl (+ 1 0) (comptime 31)) 0) : i64))
        (agree
          "typed binding"
          2147483648
          (let
            [x : i64 (+ (shl (+ 1 0) (comptime 31)) 0)]
            x))
        (agree
          "untyped binding"
          -2147483648
          (let
            [x (+ (shl (+ 1 0) (comptime 31)) 0)]
            x))
        (agree "cast operand" -2147483648 (shl (+ 1 0) (comptime 31)))
        (agree
          "computed left, u8 count (#11942)"
          0
          (+ 1 (shr (bit-not 0) (ann 3 : u8))))
        (agree
          "nested comptime left (#11942)"
          8589934592
          (shl (comptime 1073741824) 3)))]
    (if (= mismatches 0)
      42
      1)))