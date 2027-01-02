;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; Calls of out-of-line foreach helpers with lanes of every integer width,
;; `f32` and `bool` as arguments and results. More values and lane masks live
;; across the calls than there are vector registers, and shifts of narrow lanes,
;; which use the registers that reload a spilled argument, stand between them: by
;; lane counts for the unsigned types, which SSE2 runs as scalar loops. Every result
;; is that of a scalar loop over the same code. Exits 42.
(define slots : i64
  75)

(define (bits [j : i64] [k : i64]) : i64
  (let
    [x : i64 (* (+ j k) 0x1e3779b97f4a7c15)]
    (bit-xor x (shr x 29))))

(defmacro (body
  [x : Expr]
  [y : Expr]
  [k : Expr]
  [mix : Expr]
  [pick : Expr]
  [both : Expr]
  [ty : type]) : Expr
  `(let
    [v0 : ,ty (+ ,x (cast 1 : ,ty))]
    [v1 : ,ty (- ,y ,x)]
    [v2 : ,ty (+ ,y ,y)]
    [v3 : ,ty (- v0 v2)]
    [v4 : ,ty (+ v1 v3)]
    [v5 : ,ty (- v4 ,y)]
    [v6 : ,ty (+ v5 v0)]
    [v7 : ,ty (- v6 v1)]
    [v8 : ,ty (+ v7 v2)]
    [v9 : ,ty (- v8 v3)]
    [m0 : bool (< ,x ,y)]
    [m1 : bool (= v0 v1)]
    [m2 : bool (>= v2 v3)]
    [r0 : ,ty (,mix v0 v1 ,k)]
    [r1 : ,ty (,pick r0 v2 ,k)]
    [m3 : bool (,both m0 m2 v4)]
    [r2 : ,ty
      (,mix
        (if m3
          r1
          v5)
        (,pick v6 r0 ,k)
        ,k)]
    [m4 : bool (,both m3 m1 r2)]
    [s0 : ,ty
      (+
        (if m0
          r0
          v7)
        (if m1
          r1
          v8))]
    [s1 : ,ty
      (-
        (if m2
          r2
          v9)
        (if m4
          v4
          v5))]
    (+
      (+ (+ (+ v0 v1) (+ v2 v3)) (+ (+ v4 v5) (+ v6 v7)))
      (+ (+ v8 v9) (,mix s0 s1 ,k)))))

(define (mix-i8 [x : i8] [y : i8] [k : i8]) : i8
  (+
    (bit-xor
      (+
        (-
          (+ (- (+ (- (+ x y) (cast 1 : i8)) k) (cast 2 : i8)) y)
          (cast 3 : i8))
        (- (+ x (cast 5 : i8)) (+ y (cast 6 : i8))))
      (bit-or x y))
    (bit-and y x)))

(define (pick-i8 [x : i8] [y : i8] [k : i8]) : i8
  (if (< x y)
    (- (+ (- (+ (- x (cast 1 : i8)) k) (cast 2 : i8)) y) (cast 4 : i8))
    (+ (- (+ (- y (cast 3 : i8)) x) (cast 5 : i8)) k)))

(define (both-i8 [p : bool] [q : bool] [x : i8]) : bool
  (if p
    (if q
      (> (+ (- (+ x (cast 1 : i8)) (cast 2 : i8)) (cast 3 : i8)) (cast 4 : i8))
      (< (- (+ x (cast 7 : i8)) (cast 1 : i8)) (cast 9 : i8)))
    (and
      q
      (!= (- (+ (- x (cast 3 : i8)) (cast 6 : i8)) (cast 1 : i8)) (cast 2 : i8)))))

(define (kernel-i8
  [out : (&mut (Slice i8))]
  [a : (& (Slice i8))]
  [b : (& (Slice i8))]
  [k : i8]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (body (array-ref a i) (array-ref b i) k mix-i8 pick-i8 both-i8 i8))))

(define (scalar-i8
  [out : (&mut (Slice i8))]
  [a : (& (Slice i8))]
  [b : (& (Slice i8))]
  [k : i8]
  [n : i64])
  (:cold) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-i8 pick-i8 both-i8 i8))
      (set! i (+ i 1)))))

(define (suite-i8) : bool
  (let
    [a : (Array i8 75) (make-array i8 75)]
    [b : (Array i8 75) (make-array i8 75)]
    [p : (Array i8 75) (make-array i8 75)]
    [q : (Array i8 75) (make-array i8 75)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (cast (bits j 1) : i8))
      (set! (array-ref b j) (cast (bits j 1000) : i8))
      (set! j (+ j 1)))
    (while (<= n slots)
      (kernel-i8 (&mut p) (& a) (& b) (cast 3 : i8) n)
      (scalar-i8 (&mut q) (& a) (& b) (cast 3 : i8) n)
      (set! j 0)
      (while (< j slots)
        (when (!= (array-ref p j) (array-ref q j)) (set! ok false))
        (set! j (+ j 1)))
      (set! n (+ n 1)))
    ok))

(define (mix-u8 [x : u8] [y : u8] [k : u8]) : u8
  (+
    (bit-xor
      (+
        (-
          (+ (- (+ (- (+ x y) (cast 1 : u8)) k) (cast 2 : u8)) y)
          (cast 3 : u8))
        (- (+ x (cast 5 : u8)) (+ y (cast 6 : u8))))
      (shl x (bit-and y (cast 3 : u8))))
    (shr y (bit-and x (cast 3 : u8)))))

(define (pick-u8 [x : u8] [y : u8] [k : u8]) : u8
  (if (< x y)
    (- (+ (- (+ (- x (cast 1 : u8)) k) (cast 2 : u8)) y) (cast 4 : u8))
    (+ (- (+ (- y (cast 3 : u8)) x) (cast 5 : u8)) k)))

(define (both-u8 [p : bool] [q : bool] [x : u8]) : bool
  (if p
    (if q
      (> (+ (- (+ x (cast 1 : u8)) (cast 2 : u8)) (cast 3 : u8)) (cast 4 : u8))
      (< (- (+ x (cast 7 : u8)) (cast 1 : u8)) (cast 9 : u8)))
    (and
      q
      (!= (- (+ (- x (cast 3 : u8)) (cast 6 : u8)) (cast 1 : u8)) (cast 2 : u8)))))

(define (kernel-u8
  [out : (&mut (Slice u8))]
  [a : (& (Slice u8))]
  [b : (& (Slice u8))]
  [k : u8]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (body (array-ref a i) (array-ref b i) k mix-u8 pick-u8 both-u8 u8))))

(define (scalar-u8
  [out : (&mut (Slice u8))]
  [a : (& (Slice u8))]
  [b : (& (Slice u8))]
  [k : u8]
  [n : i64])
  (:cold) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-u8 pick-u8 both-u8 u8))
      (set! i (+ i 1)))))

(define (suite-u8) : bool
  (let
    [a : (Array u8 75) (make-array u8 75)]
    [b : (Array u8 75) (make-array u8 75)]
    [p : (Array u8 75) (make-array u8 75)]
    [q : (Array u8 75) (make-array u8 75)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (cast (bits j 1) : u8))
      (set! (array-ref b j) (cast (bits j 1000) : u8))
      (set! j (+ j 1)))
    (while (<= n slots)
      (kernel-u8 (&mut p) (& a) (& b) (cast 3 : u8) n)
      (scalar-u8 (&mut q) (& a) (& b) (cast 3 : u8) n)
      (set! j 0)
      (while (< j slots)
        (when (!= (array-ref p j) (array-ref q j)) (set! ok false))
        (set! j (+ j 1)))
      (set! n (+ n 1)))
    ok))

(define (mix-i16 [x : i16] [y : i16] [k : i16]) : i16
  (+
    (bit-xor
      (+
        (-
          (+ (- (+ (- (+ x y) (cast 1 : i16)) k) (cast 2 : i16)) y)
          (cast 3 : i16))
        (- (+ x (cast 5 : i16)) (+ y (cast 6 : i16))))
      (bit-or x y))
    (bit-and y x)))

(define (pick-i16 [x : i16] [y : i16] [k : i16]) : i16
  (if (< x y)
    (- (+ (- (+ (- x (cast 1 : i16)) k) (cast 2 : i16)) y) (cast 4 : i16))
    (+ (- (+ (- y (cast 3 : i16)) x) (cast 5 : i16)) k)))

(define (both-i16 [p : bool] [q : bool] [x : i16]) : bool
  (if p
    (if q
      (>
        (+ (- (+ x (cast 1 : i16)) (cast 2 : i16)) (cast 3 : i16))
        (cast 4 : i16))
      (< (- (+ x (cast 7 : i16)) (cast 1 : i16)) (cast 9 : i16)))
    (and
      q
      (!=
        (- (+ (- x (cast 3 : i16)) (cast 6 : i16)) (cast 1 : i16))
        (cast 2 : i16)))))

(define (kernel-i16
  [out : (&mut (Slice i16))]
  [a : (& (Slice i16))]
  [b : (& (Slice i16))]
  [k : i16]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (body (array-ref a i) (array-ref b i) k mix-i16 pick-i16 both-i16 i16))))

(define (scalar-i16
  [out : (&mut (Slice i16))]
  [a : (& (Slice i16))]
  [b : (& (Slice i16))]
  [k : i16]
  [n : i64])
  (:cold) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-i16 pick-i16 both-i16 i16))
      (set! i (+ i 1)))))

(define (suite-i16) : bool
  (let
    [a : (Array i16 75) (make-array i16 75)]
    [b : (Array i16 75) (make-array i16 75)]
    [p : (Array i16 75) (make-array i16 75)]
    [q : (Array i16 75) (make-array i16 75)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (cast (bits j 1) : i16))
      (set! (array-ref b j) (cast (bits j 1000) : i16))
      (set! j (+ j 1)))
    (while (<= n slots)
      (kernel-i16 (&mut p) (& a) (& b) (cast 3 : i16) n)
      (scalar-i16 (&mut q) (& a) (& b) (cast 3 : i16) n)
      (set! j 0)
      (while (< j slots)
        (when (!= (array-ref p j) (array-ref q j)) (set! ok false))
        (set! j (+ j 1)))
      (set! n (+ n 1)))
    ok))

(define (mix-u16 [x : u16] [y : u16] [k : u16]) : u16
  (+
    (bit-xor
      (+
        (-
          (+ (- (+ (- (+ x y) (cast 1 : u16)) k) (cast 2 : u16)) y)
          (cast 3 : u16))
        (- (+ x (cast 5 : u16)) (+ y (cast 6 : u16))))
      (shl x (bit-and y (cast 3 : u16))))
    (shr y (bit-and x (cast 3 : u16)))))

(define (pick-u16 [x : u16] [y : u16] [k : u16]) : u16
  (if (< x y)
    (- (+ (- (+ (- x (cast 1 : u16)) k) (cast 2 : u16)) y) (cast 4 : u16))
    (+ (- (+ (- y (cast 3 : u16)) x) (cast 5 : u16)) k)))

(define (both-u16 [p : bool] [q : bool] [x : u16]) : bool
  (if p
    (if q
      (>
        (+ (- (+ x (cast 1 : u16)) (cast 2 : u16)) (cast 3 : u16))
        (cast 4 : u16))
      (< (- (+ x (cast 7 : u16)) (cast 1 : u16)) (cast 9 : u16)))
    (and
      q
      (!=
        (- (+ (- x (cast 3 : u16)) (cast 6 : u16)) (cast 1 : u16))
        (cast 2 : u16)))))

(define (kernel-u16
  [out : (&mut (Slice u16))]
  [a : (& (Slice u16))]
  [b : (& (Slice u16))]
  [k : u16]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (body (array-ref a i) (array-ref b i) k mix-u16 pick-u16 both-u16 u16))))

(define (scalar-u16
  [out : (&mut (Slice u16))]
  [a : (& (Slice u16))]
  [b : (& (Slice u16))]
  [k : u16]
  [n : i64])
  (:cold) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-u16 pick-u16 both-u16 u16))
      (set! i (+ i 1)))))

(define (suite-u16) : bool
  (let
    [a : (Array u16 75) (make-array u16 75)]
    [b : (Array u16 75) (make-array u16 75)]
    [p : (Array u16 75) (make-array u16 75)]
    [q : (Array u16 75) (make-array u16 75)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (cast (bits j 1) : u16))
      (set! (array-ref b j) (cast (bits j 1000) : u16))
      (set! j (+ j 1)))
    (while (<= n slots)
      (kernel-u16 (&mut p) (& a) (& b) (cast 3 : u16) n)
      (scalar-u16 (&mut q) (& a) (& b) (cast 3 : u16) n)
      (set! j 0)
      (while (< j slots)
        (when (!= (array-ref p j) (array-ref q j)) (set! ok false))
        (set! j (+ j 1)))
      (set! n (+ n 1)))
    ok))

(define (mix-i32 [x : i32] [y : i32] [k : i32]) : i32
  (+
    (bit-xor
      (+
        (-
          (+ (- (+ (- (+ x y) (cast 1 : i32)) k) (cast 2 : i32)) y)
          (cast 3 : i32))
        (- (+ x (cast 5 : i32)) (+ y (cast 6 : i32))))
      (bit-or x y))
    (bit-and y x)))

(define (pick-i32 [x : i32] [y : i32] [k : i32]) : i32
  (if (< x y)
    (- (+ (- (+ (- x (cast 1 : i32)) k) (cast 2 : i32)) y) (cast 4 : i32))
    (+ (- (+ (- y (cast 3 : i32)) x) (cast 5 : i32)) k)))

(define (both-i32 [p : bool] [q : bool] [x : i32]) : bool
  (if p
    (if q
      (>
        (+ (- (+ x (cast 1 : i32)) (cast 2 : i32)) (cast 3 : i32))
        (cast 4 : i32))
      (< (- (+ x (cast 7 : i32)) (cast 1 : i32)) (cast 9 : i32)))
    (and
      q
      (!=
        (- (+ (- x (cast 3 : i32)) (cast 6 : i32)) (cast 1 : i32))
        (cast 2 : i32)))))

(define (kernel-i32
  [out : (&mut (Slice i32))]
  [a : (& (Slice i32))]
  [b : (& (Slice i32))]
  [k : i32]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (body (array-ref a i) (array-ref b i) k mix-i32 pick-i32 both-i32 i32))))

(define (scalar-i32
  [out : (&mut (Slice i32))]
  [a : (& (Slice i32))]
  [b : (& (Slice i32))]
  [k : i32]
  [n : i64])
  (:cold) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-i32 pick-i32 both-i32 i32))
      (set! i (+ i 1)))))

(define (suite-i32) : bool
  (let
    [a : (Array i32 75) (make-array i32 75)]
    [b : (Array i32 75) (make-array i32 75)]
    [p : (Array i32 75) (make-array i32 75)]
    [q : (Array i32 75) (make-array i32 75)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (cast (bits j 1) : i32))
      (set! (array-ref b j) (cast (bits j 1000) : i32))
      (set! j (+ j 1)))
    (while (<= n slots)
      (kernel-i32 (&mut p) (& a) (& b) (cast 3 : i32) n)
      (scalar-i32 (&mut q) (& a) (& b) (cast 3 : i32) n)
      (set! j 0)
      (while (< j slots)
        (when (!= (array-ref p j) (array-ref q j)) (set! ok false))
        (set! j (+ j 1)))
      (set! n (+ n 1)))
    ok))

(define (mix-u32 [x : u32] [y : u32] [k : u32]) : u32
  (+
    (bit-xor
      (+
        (-
          (+ (- (+ (- (+ x y) (cast 1 : u32)) k) (cast 2 : u32)) y)
          (cast 3 : u32))
        (- (+ x (cast 5 : u32)) (+ y (cast 6 : u32))))
      (shl x (bit-and y (cast 3 : u32))))
    (shr y (bit-and x (cast 3 : u32)))))

(define (pick-u32 [x : u32] [y : u32] [k : u32]) : u32
  (if (< x y)
    (- (+ (- (+ (- x (cast 1 : u32)) k) (cast 2 : u32)) y) (cast 4 : u32))
    (+ (- (+ (- y (cast 3 : u32)) x) (cast 5 : u32)) k)))

(define (both-u32 [p : bool] [q : bool] [x : u32]) : bool
  (if p
    (if q
      (>
        (+ (- (+ x (cast 1 : u32)) (cast 2 : u32)) (cast 3 : u32))
        (cast 4 : u32))
      (< (- (+ x (cast 7 : u32)) (cast 1 : u32)) (cast 9 : u32)))
    (and
      q
      (!=
        (- (+ (- x (cast 3 : u32)) (cast 6 : u32)) (cast 1 : u32))
        (cast 2 : u32)))))

(define (kernel-u32
  [out : (&mut (Slice u32))]
  [a : (& (Slice u32))]
  [b : (& (Slice u32))]
  [k : u32]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (body (array-ref a i) (array-ref b i) k mix-u32 pick-u32 both-u32 u32))))

(define (scalar-u32
  [out : (&mut (Slice u32))]
  [a : (& (Slice u32))]
  [b : (& (Slice u32))]
  [k : u32]
  [n : i64])
  (:cold) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-u32 pick-u32 both-u32 u32))
      (set! i (+ i 1)))))

(define (suite-u32) : bool
  (let
    [a : (Array u32 75) (make-array u32 75)]
    [b : (Array u32 75) (make-array u32 75)]
    [p : (Array u32 75) (make-array u32 75)]
    [q : (Array u32 75) (make-array u32 75)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (cast (bits j 1) : u32))
      (set! (array-ref b j) (cast (bits j 1000) : u32))
      (set! j (+ j 1)))
    (while (<= n slots)
      (kernel-u32 (&mut p) (& a) (& b) (cast 3 : u32) n)
      (scalar-u32 (&mut q) (& a) (& b) (cast 3 : u32) n)
      (set! j 0)
      (while (< j slots)
        (when (!= (array-ref p j) (array-ref q j)) (set! ok false))
        (set! j (+ j 1)))
      (set! n (+ n 1)))
    ok))

(define (mix-i64 [x : i64] [y : i64] [k : i64]) : i64
  (+
    (bit-xor
      (+
        (-
          (+ (- (+ (- (+ x y) (cast 1 : i64)) k) (cast 2 : i64)) y)
          (cast 3 : i64))
        (- (+ x (cast 5 : i64)) (+ y (cast 6 : i64))))
      (bit-or x y))
    (bit-and y x)))

(define (pick-i64 [x : i64] [y : i64] [k : i64]) : i64
  (if (< x y)
    (- (+ (- (+ (- x (cast 1 : i64)) k) (cast 2 : i64)) y) (cast 4 : i64))
    (+ (- (+ (- y (cast 3 : i64)) x) (cast 5 : i64)) k)))

(define (both-i64 [p : bool] [q : bool] [x : i64]) : bool
  (if p
    (if q
      (>
        (+ (- (+ x (cast 1 : i64)) (cast 2 : i64)) (cast 3 : i64))
        (cast 4 : i64))
      (< (- (+ x (cast 7 : i64)) (cast 1 : i64)) (cast 9 : i64)))
    (and
      q
      (!=
        (- (+ (- x (cast 3 : i64)) (cast 6 : i64)) (cast 1 : i64))
        (cast 2 : i64)))))

(define (kernel-i64
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [k : i64]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [_
        (cfg
          call
          (begin
            (while (< (program-index) 0)
              unit)
            (program-index))
          0)]
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-i64 pick-i64 both-i64 i64)))))

(define (scalar-i64
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [k : i64]
  [n : i64])
  (:cold) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-i64 pick-i64 both-i64 i64))
      (set! i (+ i 1)))))

(define (suite-i64) : bool
  (let
    [a : (Array i64 75) (make-array i64 75)]
    [b : (Array i64 75) (make-array i64 75)]
    [p : (Array i64 75) (make-array i64 75)]
    [q : (Array i64 75) (make-array i64 75)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (cast (bits j 1) : i64))
      (set! (array-ref b j) (cast (bits j 1000) : i64))
      (set! j (+ j 1)))
    (while (<= n slots)
      (kernel-i64 (&mut p) (& a) (& b) (cast 3 : i64) n)
      (scalar-i64 (&mut q) (& a) (& b) (cast 3 : i64) n)
      (set! j 0)
      (while (< j slots)
        (when (!= (array-ref p j) (array-ref q j)) (set! ok false))
        (set! j (+ j 1)))
      (set! n (+ n 1)))
    ok))

(define (mix-u64 [x : u64] [y : u64] [k : u64]) : u64
  (+
    (bit-xor
      (+
        (-
          (+ (- (+ (- (+ x y) (cast 1 : u64)) k) (cast 2 : u64)) y)
          (cast 3 : u64))
        (- (+ x (cast 5 : u64)) (+ y (cast 6 : u64))))
      (shl x (bit-and y (cast 3 : u64))))
    (shr y (bit-and x (cast 3 : u64)))))

(define (pick-u64 [x : u64] [y : u64] [k : u64]) : u64
  (if (< x y)
    (- (+ (- (+ (- x (cast 1 : u64)) k) (cast 2 : u64)) y) (cast 4 : u64))
    (+ (- (+ (- y (cast 3 : u64)) x) (cast 5 : u64)) k)))

(define (both-u64 [p : bool] [q : bool] [x : u64]) : bool
  (if p
    (if q
      (>
        (+ (- (+ x (cast 1 : u64)) (cast 2 : u64)) (cast 3 : u64))
        (cast 4 : u64))
      (< (- (+ x (cast 7 : u64)) (cast 1 : u64)) (cast 9 : u64)))
    (and
      q
      (!=
        (- (+ (- x (cast 3 : u64)) (cast 6 : u64)) (cast 1 : u64))
        (cast 2 : u64)))))

(define (kernel-u64
  [out : (&mut (Slice u64))]
  [a : (& (Slice u64))]
  [b : (& (Slice u64))]
  [k : u64]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (body (array-ref a i) (array-ref b i) k mix-u64 pick-u64 both-u64 u64))))

(define (scalar-u64
  [out : (&mut (Slice u64))]
  [a : (& (Slice u64))]
  [b : (& (Slice u64))]
  [k : u64]
  [n : i64])
  (:cold) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-u64 pick-u64 both-u64 u64))
      (set! i (+ i 1)))))

(define (suite-u64) : bool
  (let
    [a : (Array u64 75) (make-array u64 75)]
    [b : (Array u64 75) (make-array u64 75)]
    [p : (Array u64 75) (make-array u64 75)]
    [q : (Array u64 75) (make-array u64 75)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (cast (bits j 1) : u64))
      (set! (array-ref b j) (cast (bits j 1000) : u64))
      (set! j (+ j 1)))
    (while (<= n slots)
      (kernel-u64 (&mut p) (& a) (& b) (cast 3 : u64) n)
      (scalar-u64 (&mut q) (& a) (& b) (cast 3 : u64) n)
      (set! j 0)
      (while (< j slots)
        (when (!= (array-ref p j) (array-ref q j)) (set! ok false))
        (set! j (+ j 1)))
      (set! n (+ n 1)))
    ok))

(define (mix-f32 [x : f32] [y : f32] [k : f32]) : f32
  (+
    (- (+ (- (+ (- (+ x y) (cast 1 : f32)) k) (cast 2 : f32)) y) (cast 3 : f32))
    (- (+ x (cast 5 : f32)) (+ y (cast 6 : f32)))))

(define (pick-f32 [x : f32] [y : f32] [k : f32]) : f32
  (if (< x y)
    (- (+ (- (+ (- x (cast 1 : f32)) k) (cast 2 : f32)) y) (cast 4 : f32))
    (+ (- (+ (- y (cast 3 : f32)) x) (cast 5 : f32)) k)))

(define (both-f32 [p : bool] [q : bool] [x : f32]) : bool
  (if p
    (if q
      (>
        (+ (- (+ x (cast 1 : f32)) (cast 2 : f32)) (cast 3 : f32))
        (cast 4 : f32))
      (< (- (+ x (cast 7 : f32)) (cast 1 : f32)) (cast 9 : f32)))
    (and
      q
      (!=
        (- (+ (- x (cast 3 : f32)) (cast 6 : f32)) (cast 1 : f32))
        (cast 2 : f32)))))

(define (kernel-f32
  [out : (&mut (Slice f32))]
  [a : (& (Slice f32))]
  [b : (& (Slice f32))]
  [k : f32]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (body (array-ref a i) (array-ref b i) k mix-f32 pick-f32 both-f32 f32))))

(define (scalar-f32
  [out : (&mut (Slice f32))]
  [a : (& (Slice f32))]
  [b : (& (Slice f32))]
  [k : f32]
  [n : i64])
  (:cold) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (set!
        (array-ref out i)
        (body (array-ref a i) (array-ref b i) k mix-f32 pick-f32 both-f32 f32))
      (set! i (+ i 1)))))

(define (suite-f32) : bool
  (let
    [a : (Array f32 75) (make-array f32 75)]
    [b : (Array f32 75) (make-array f32 75)]
    [p : (Array f32 75) (make-array f32 75)]
    [q : (Array f32 75) (make-array f32 75)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (cast (- (% (* j 7) 31) 15) : f32))
      (set! (array-ref b j) (cast (- (% (* j 11) 29) 14) : f32))
      (set! j (+ j 1)))
    (while (<= n slots)
      (kernel-f32 (&mut p) (& a) (& b) (cast 3 : f32) n)
      (scalar-f32 (&mut q) (& a) (& b) (cast 3 : f32) n)
      (set! j 0)
      (while (< j slots)
        (when (!= (array-ref p j) (array-ref q j)) (set! ok false))
        (set! j (+ j 1)))
      (set! n (+ n 1)))
    ok))

(define (main) : i64
  (cond
    [(not (suite-i8)) 1]
    [(not (suite-u8)) 2]
    [(not (suite-i16)) 3]
    [(not (suite-u16)) 4]
    [(not (suite-i32)) 5]
    [(not (suite-u32)) 6]
    [(not (suite-i64)) 7]
    [(not (suite-u64)) 8]
    [(not (suite-f32)) 9]
    [else 42]))