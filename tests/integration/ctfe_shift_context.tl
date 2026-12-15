; A comptime shift of an untyped value has its run-time type (#11846): the
; context's, else a bare literal's peer (the count), else the left operand's
; own (i32 when computed). Each row checks the comptime value, the same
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
          "scrutinee computed"
          0
          (match (shr (bit-not 0) (ann 3 : u8))
            [31 31]
            [_ 0])))]
    (if (= mismatches 0)
      42
      1)))