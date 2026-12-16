; A comptime shift of an untyped value has its run-time type (#11846): the
; context's, else a bare literal's peer (the count), else the left operand's
; own (i32 when computed; a nested `comptime` is an i64). Each row checks the comptime value, the same
; expression at run time and the expected value; any disagreement
; prints the row and fails the exit.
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
        (agree "i32 context" 98304 (ann (shl 3 (ann 15 : i16)) : i32))
        (agree
          "i32 context nested"
          98305
          (ann (+ (shl 3 (ann 15 : i16)) 1) : i32))
        (agree "cast computed" -1 (shr (bit-not 0) (ann 3 : u8)))
        (agree "cast literal peer" -32768 (shl 3 (ann 15 : i16)))
        (agree
          "cast if left"
          98304
          (shl
            (if true
              3
              4)
            (ann 15 : i16)))
        (agree
          "cast comptime left"
          8589934592
          (shl (comptime 1) (ann 33 : i64)))
        (agree
          "let computed"
          -1073741824
          (let
            [x (shr (+ 2147483647 1) (ann 1 : u8))]
            x))
        (agree
          "let literal peer"
          -32768
          (let
            [x (shl 3 (ann 15 : i16))]
            x))
        (agree
          "comptime in computed left"
          6000000000
          (shl (+ (comptime 3000000000) 0) (ann 1 : i64)))
        (agree
          "comptime if left"
          6000000000
          (shl
            (if true
              (comptime 3000000000)
              0)
            (ann 1 : i64)))
        (agree
          "comptime sum left"
          6000000000
          (shl (+ (comptime (+ 1500000000 1500000000)) 0) (ann 1 : i64)))
        (agree
          "macro comptime left"
          6000000000
          (shl (+ (ct 3000000000) 0) (ann 1 : i64)))
        (agree
          "comptime body at i64"
          511
          (bit-xor
            (comptime (- 1500000000 (ann 1 : u16)))
            (comptime (* 1500000000 1))))
        (agree
          "let comptime left"
          6000000000
          (let
            [x (shl (+ (comptime 3000000000) 0) (ann 1 : i64))]
            x))
        (agree
          "scrutinee comptime left"
          1
          (match (shl (+ (comptime 3000000000) 0) (ann 1 : i64))
            [6000000000 1]
            [_ 2]))
        (agree
          "comptime count 33"
          8589934592
          (shl (+ (comptime 1) 0) (ann 33 : i64)))
        (agree
          "bit-not comptime count 33"
          -17179869184
          (shl (bit-not (comptime 1)) (ann 33 : i64)))
        (agree
          "begin comptime count 33"
          8589934592
          (shl
            (+
              ;; lint-allow: single-begin -- a `begin` around the comptime
              (begin
                (comptime 1))
              0)
            (ann 33 : i64)))
        (agree
          "match comptime count 33"
          8589934592
          (shl
            (+
              (match 1
                [_ (comptime 1)])
              0)
            (ann 33 : i64)))
        (agree
          "let body comptime count 33"
          8589934592
          (shl
            (+
              (let
                [_y 1]
                (comptime 1))
              0)
            (ann 33 : i64)))
        (agree
          "scrutinee computed"
          0
          (match (shr (bit-not 0) (ann 3 : u8))
            [31 31]
            [_ 0])))]
    (if (= mismatches 0)
      42
      1)))