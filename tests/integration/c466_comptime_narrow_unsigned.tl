;; Regression (#10944): (comptime e) preserves narrow signed/unsigned and u64 integer types.
(define (take-u8 [x : u8]) : u8
  x)

(define (take-u64 [x : u64]) : u64
  x)

(define (main) : i64
  (let
    [a : u8 (comptime (+ (ann 3 : u8) (ann 4 : u8)))]
    [b : u16 (comptime (+ (ann 300 : u16) (ann 400 : u16)))]
    [c : u32 (comptime (+ (ann 70000 : u32) (ann 1000 : u32)))]
    [d : i8 (comptime -1)]
    [e : i8 (comptime -128)]
    [f : i16 (comptime -32768)]
    [g : i32 (comptime -2147483648)]
    [h : u64 (comptime 10000000000000000000)]
    [i (comptime (+ (ann 10000000000000000000 : u64) (ann 7 : u64)))]
    [j (comptime (+ (ann 10 : u8) (ann 20 : u8)))]
    [k : u8 (comptime (+ (comptime (ann 1 : u8)) (comptime (ann 2 : u8))))]
    [l : u8 (comptime (+ 5 6))]
    (if (and
      (= a 7)
      (= b 700)
      (= c 71000)
      (= d -1)
      (= e -128)
      (= f -32768)
      (= g -2147483648)
      (= h 10000000000000000000)
      (= (take-u64 i) 10000000000000000007)
      (= (take-u8 j) 30)
      (= k 3)
      (= l 11))
      42
      1)))