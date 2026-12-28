;; Float operations between 6, 12 and 18 live float values, on every pair of
;; NaNs, zeros, infinities and finite values. A scratch taken from a live value,
;; swapped operands or a compare that forgets the unordered case changes the
;; digest. Compares are checked against `order-bits`, which reads the bits as
;; integers; the rest against the same operation with nothing live around it.
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.math)

(defmacro (mix [r : Expr] [v : Expr]) : i64
  `(bit-and (+ (* ,r 31) ,v) 0xffffffffff))

;; Holds six words of `p` across `body`. They are rotated in memory first, so no
;; later load can bring them back.
(defmacro (hold [p : Expr] [i : Expr] [ty : type] [body : Expr]) : i64
  `(let
    [a : ,ty (array-ref ,p ,i)]
    [b : ,ty (array-ref ,p (+ ,i 1))]
    [c : ,ty (array-ref ,p (+ ,i 2))]
    [d : ,ty (array-ref ,p (+ ,i 3))]
    [e : ,ty (array-ref ,p (+ ,i 4))]
    [f : ,ty (array-ref ,p (+ ,i 5))]
    (set! (array-ref ,p ,i) b)
    (set! (array-ref ,p (+ ,i 1)) c)
    (set! (array-ref ,p (+ ,i 2)) d)
    (set! (array-ref ,p (+ ,i 3)) e)
    (set! (array-ref ,p (+ ,i 4)) f)
    (set! (array-ref ,p (+ ,i 5)) a)
    (let
      [r : i64 ,body]
      (mix
        (mix (mix r (cast (- a b) : i64)) (cast (- c d) : i64))
        (cast (- (- e f) a) : i64)))))

;; What `hold` adds to the digest `r` of its body.
(defmacro (define-held-digest [name : Expr] [ty : type]) : Decls
  `(begin
    (define (,name [p : (&mut (Array ,ty 18))] [n : i64] [r : i64])
      (:cold) : i64
      (let
        [h : i64 r]
        (for [g (iterator.range 0 n)]
          (let
            [i : i64 (* 6 (- (- n g) 1))]
            [a : ,ty (array-ref p i)]
            (for [j (iterator.range 0 5)]
              (set! (array-ref p (+ i j)) (array-ref p (+ i (+ j 1)))))
            (set! (array-ref p (+ i 5)) a)
            (set! h (mix h (cast (- a (array-ref p i)) : i64)))
            (set!
              h
              (mix
                h
                (cast (- (array-ref p (+ i 1)) (array-ref p (+ i 2))) : i64)))
            (set!
              h
              (mix
                h
                (cast
                  (- (- (array-ref p (+ i 3)) (array-ref p (+ i 4))) a)
                  : i64)))))
        h))))

(define-held-digest held-digest-64 f64)

(define-held-digest held-digest-32 f32)

;; `body` under 6, 12 and 18 held values.
(defmacro (levels [p : Expr] [ty : type] [body : Expr]) : i64
  `(mix
    (mix (hold ,p 0 ,ty ,body) (hold ,p 0 ,ty (hold ,p 6 ,ty ,body)))
    (hold ,p 0 ,ty (hold ,p 6 ,ty (hold ,p 12 ,ty ,body)))))

;; One bit for each compare that holds, as a branch, as a value and negated,
;; with either operand in memory.
(defmacro (compares [m : Expr] [i : Expr] [j : Expr] [x : Expr] [y : Expr]) : i64
  `(let
    [r : i64 0]
    (when (= ,x ,y) (+= r 1))
    (when (!= ,x ,y) (+= r 2))
    (when (< ,x ,y) (+= r 4))
    (when (<= ,x ,y) (+= r 8))
    (when (> ,x ,y) (+= r 16))
    (when (>= ,x ,y) (+= r 32))
    (let
      [eq : bool (= ,x (array-ref ,m ,j))]
      [ne : bool (!= (array-ref ,m ,i) ,y)]
      [lt : bool (< (array-ref ,m ,i) ,y)]
      [le : bool (<= ,x (array-ref ,m ,j))]
      [gt : bool (> ,x (array-ref ,m ,j))]
      [ge : bool (>= (array-ref ,m ,i) ,y)]
      (+=
        r
        (if eq
          64
          0))
      (+=
        r
        (if ne
          128
          0))
      (+=
        r
        (if lt
          256
          0))
      (+=
        r
        (if le
          512
          0))
      (+=
        r
        (if gt
          1024
          0))
      (+=
        r
        (if ge
          2048
          0)))
    (unless (= ,x ,y) (+= r 4096))
    (unless (!= ,x ,y) (+= r 8192))
    (unless (< ,x ,y) (+= r 16384))
    (unless (<= ,x ,y) (+= r 32768))
    (unless (> ,x ,y) (+= r 65536))
    (unless (>= ,x ,y) (+= r 131072))
    r))

;; The same bits from the sign, exponent and fraction of the operands.
(define (order-bits [x : f64] [y : f64])
  (:cold) : i64
  (let
    [top : i64 0x7fffffffffffffff]
    [inf : i64 0x7ff0000000000000]
    [a : i64 (cast (math.f64-to-bits x) : i64)]
    [b : i64 (cast (math.f64-to-bits y) : i64)]
    [p : i64
      (if (< a 0)
        (- 0 (bit-and a top))
        a)]
    [q : i64
      (if (< b 0)
        (- 0 (bit-and b top))
        b)]
    [m : i64
      (cond
        [(or (> (bit-and a top) inf) (> (bit-and b top) inf)) 2]
        [(= p q) 41]
        [(< p q) 14]
        [else 50])]
    (+ (+ m (* m 64)) (* 4096 (bit-xor m 63)))))

(defmacro (arith [ty : type] [bits : Expr] [x : Expr] [y : Expr]) : i64
  `(let
    [s : ,ty (+ ,x ,y)]
    [t : ,ty (- ,y ,x)]
    [u : ,ty (* ,x ,y)]
    [v : ,ty (/ ,x ,y)]
    [w : ,ty (- (cast 0.0 : ,ty) ,x)]
    [r : i64 0]
    (set! r (mix r (bit-and (cast (,bits s) : i64) 0xffffffff)))
    (set! r (mix r (shr (cast (,bits t) : i64) 20)))
    (set! r (mix r (shr (cast (,bits (+ u ,y)) : i64) 20)))
    (set! r (mix r (shr (cast (,bits v) : i64) 20)))
    (set! r (mix r (shr (cast (,bits w) : i64) 20)))
    (set! r (mix r (shr (cast (,bits (math.sqrt u)) : i64) 20)))
    r))

;; `x` is finite and `n` any integer: every conversion between float, integer
;; and bit pattern, narrow and unsigned ones too.
(defmacro (conversions [x : Expr] [n : Expr]) : i64
  `(let
    [r : i64 0]
    [big : f64 (+ (math.abs ,x) 9223372036854775808.0)]
    (set! r (mix r (cast ,x : i64)))
    (set! r (mix r (shr (cast (cast big : u64) : i64) 11)))
    (set! r (mix r (cast (cast (cast ,x : f32) : f64) : i64)))
    (set! r (mix r (shr (cast (math.f64-to-bits (cast ,n : f64)) : i64) 9)))
    (set!
      r
      (mix
        r
        (shr (cast (math.f64-to-bits (cast (cast ,n : u64) : f64)) : i64) 9)))
    (set!
      r
      (mix r (cast (math.f32-to-bits (cast (cast ,n : u64) : f32)) : i64)))
    (set!
      r
      (mix r (cast (math.f32-to-bits (cast (cast ,n : u32) : f32)) : i64)))
    (set! r (mix r (cast (cast (cast ,n : i32) : f64) : i64)))
    (set! r (mix r (cast (cast (cast ,n : u8) : f64) : i64)))
    (set! r (mix r (cast (cast (cast ,n : i16) : f32) : i64)))
    r))

;; Loop variables swap, rotate and take constants on one edge.
(defmacro (edges [x : Expr] [n : Expr]) : i64
  `(let
    [a : f64 ,x]
    [b : f64 3.0]
    [c : f64 (cast (bit-and ,n 255) : f64)]
    [k : i64 (+ (bit-and ,n 3) 2)]
    (while (> k 0)
      (let
        [t : f64 a]
        (set! a b)
        (set! b (+ c 1.0))
        (set! c t)
        (when (< t b) (set! c 0.0)))
      (set! k (- k 1)))
    (mix (mix (cast a : i64) (cast b : i64)) (cast c : i64))))

;; Two loads, two stores and a choice between live values.
(defmacro (memory [m : Expr] [i : Expr] [j : Expr] [x : Expr]) : i64
  `(let
    [a : f64 (array-ref ,m ,i)]
    [b : f64 (array-ref ,m (bit-xor ,i 1))]
    (set! (array-ref ,m ,j) (- a b))
    (set! (array-ref ,m (bit-xor ,j 1)) (- (array-ref ,m ,i) ,x))
    (let
      [c : f64
        (if (< a b)
          ,x
          (array-ref ,m ,j))]
      (mix (cast (- b a) : i64) (cast (- c b) : i64)))))

(defmacro (define-pair-cases
  [held-compares : Expr]
  [held-arith : Expr]
  [alone-arith : Expr]
  [ty : type]
  [bits : Expr]) : Decls
  `(begin
    (define (,held-compares
      [p : (&mut (Array ,ty 18))]
      [m : (& (Array ,ty 12))]
      [i : i64]
      [j : i64]) : i64
      (let
        [x : ,ty (array-ref m i)]
        [y : ,ty (array-ref m j)]
        (levels p ,ty (compares m i j x y))))
    (define (,held-arith
      [p : (&mut (Array ,ty 18))]
      [m : (& (Array ,ty 12))]
      [i : i64]
      [j : i64]) : i64
      (let
        [x : ,ty (array-ref m i)]
        [y : ,ty (array-ref m j)]
        (levels p ,ty (arith ,ty ,bits x y))))
    (define (,alone-arith [x : ,ty] [y : ,ty])
      (:cold) : i64
      (arith ,ty ,bits x y))))

(define-pair-cases
  held-compares-64
  held-arith-64
  alone-arith-64
  f64
  math.f64-to-bits)

(define-pair-cases
  held-compares-32
  held-arith-32
  alone-arith-32
  f32
  math.f32-to-bits)

(define (held-conversions [p : (&mut (Array f64 18))] [x : f64] [n : i64]) : i64
  (levels p f64 (conversions x n)))

(define (alone-conversions [x : f64] [n : i64])
  (:cold) : i64
  (conversions x n))

(define (held-edges [p : (&mut (Array f64 18))] [x : f64] [n : i64]) : i64
  (levels p f64 (edges x n)))

(define (alone-edges [x : f64] [n : i64])
  (:cold) : i64
  (edges x n))

(define (held-memory
  [p : (&mut (Array f64 18))]
  [m : (&mut (Array f64 8))]
  [i : i64]
  [j : i64]
  [x : f64]) : i64
  (levels p f64 (memory m i j x)))

(define (alone-memory [m : (&mut (Array f64 8))] [i : i64] [j : i64] [x : f64])
  (:cold) : i64
  (memory m i j x))

(define (values-64)
  (:cold) : (Array f64 12)
  (array
    (math.f64-from-bits (cast 0x7ff8000000000001 : u64))
    (math.f64-from-bits (cast 0xfff8000000000002 : u64))
    0.0
    -0.0
    (math.f64-from-bits (cast 0x7ff0000000000000 : u64))
    (math.f64-from-bits (cast 0xfff0000000000000 : u64))
    1.0
    -1.0
    2.5
    -300.25
    (math.f64-from-bits (cast 1 : u64))
    1.0e300))

(define (values-32)
  (:cold) : (Array f32 12)
  (array
    (math.f32-from-bits (cast 0x7fc00001 : u32))
    (math.f32-from-bits (cast 0xffc00002 : u32))
    (cast 0.0 : f32)
    (cast -0.0 : f32)
    (math.f32-from-bits (cast 0x7f800000 : u32))
    (math.f32-from-bits (cast 0xff800000 : u32))
    (cast 1.0 : f32)
    (cast -1.0 : f32)
    (cast 2.5 : f32)
    (cast -300.25 : f32)
    (math.f32-from-bits (cast 1 : u32))
    (cast 1.0e30 : f32)))

(defmacro (define-new-held [name : Expr] [ty : type]) : Decls
  `(begin
    (define (,name [s : i64])
      (:cold) : (Array ,ty 18)
      (let
        [p : (Array ,ty 18) (make-array ,ty 18)]
        (for [i (iterator.range 0 18)]
          (set! (array-ref p i) (cast (- (* (+ i s) 257) (* i i)) : ,ty)))
        p))))

(define-new-held new-held-64 f64)

(define-new-held new-held-32 f32)

;; The digest `levels` gives when each body gives `a`, `b` and `c`.
(define (levels-64 [s : i64] [a : i64] [b : i64] [c : i64])
  (:cold) : i64
  (let
    [q : (Array f64 18) (new-held-64 s)]
    (mix
      (mix (held-digest-64 (&mut q) 1 a) (held-digest-64 (&mut q) 2 b))
      (held-digest-64 (&mut q) 3 c))))

(define (levels-32 [s : i64] [a : i64] [b : i64] [c : i64])
  (:cold) : i64
  (let
    [q : (Array f32 18) (new-held-32 s)]
    (mix
      (mix (held-digest-32 (&mut q) 1 a) (held-digest-32 (&mut q) 2 b))
      (held-digest-32 (&mut q) 3 c))))

(define (expect [what : String] [ok : bool])
  (:cold) : i64
  (if ok
    0
    (begin
      (io.println "{} differs" what)
      1)))

(define (pair-cases [i : i64] [j : i64])
  (:cold) : i64
  (let
    [m : (Array f64 12) (values-64)]
    [n : (Array f32 12) (values-32)]
    [s : i64 (+ (* i 12) j)]
    [p : (Array f64 18) (new-held-64 s)]
    [q : (Array f32 18) (new-held-32 s)]
    [r : (Array f64 18) (new-held-64 s)]
    [t : (Array f32 18) (new-held-32 s)]
    [o : i64 (order-bits (array-ref m i) (array-ref m j))]
    [o32 : i64
      (order-bits (cast (array-ref n i) : f64) (cast (array-ref n j) : f64))]
    [a : i64 (alone-arith-64 (array-ref m i) (array-ref m j))]
    [a32 : i64 (alone-arith-32 (array-ref n i) (array-ref n j))]
    (+
      (+
        (expect
          "f64 compare"
          (= (held-compares-64 (&mut p) (& m) i j) (levels-64 s o o o)))
        (expect
          "f32 compare"
          (= (held-compares-32 (&mut q) (& n) i j) (levels-32 s o32 o32 o32))))
      (+
        (expect
          "f64 arithmetic"
          (= (held-arith-64 (&mut r) (& m) i j) (levels-64 s a a a)))
        (expect
          "f32 arithmetic"
          (= (held-arith-32 (&mut t) (& n) i j) (levels-32 s a32 a32 a32)))))))

(define (number-cases [s : i64])
  (:cold) : i64
  (let
    [n : i64 (- (* s 0x0123456789abcdf) (* s (* s 977)))]
    [x : f64 (/ (cast (- (* s 7919) 60000) : f64) 8.0)]
    [p : (Array f64 18) (new-held-64 s)]
    [q : (Array f64 18) (new-held-64 s)]
    [r : (Array f64 18) (new-held-64 s)]
    [m : (Array f64 8) (array 1.0 -2.0 3.0 x -5.0 6.0 7.5 8.0)]
    [k : (Array f64 8) (array 1.0 -2.0 3.0 x -5.0 6.0 7.5 8.0)]
    [i : i64 (bit-and s 7)]
    [j : i64 (bit-and (shr s 1) 7)]
    [c : i64 (alone-conversions x n)]
    [e : i64 (alone-edges x n)]
    [m0 : i64 (alone-memory (&mut k) i j x)]
    [m1 : i64 (alone-memory (&mut k) i j x)]
    [m2 : i64 (alone-memory (&mut k) i j x)]
    (+
      (expect
        "conversion"
        (= (held-conversions (&mut p) x n) (levels-64 s c c c)))
      (+
        (expect "edge" (= (held-edges (&mut q) x n) (levels-64 s e e e)))
        (expect
          "memory"
          (and
            (= (held-memory (&mut r) (&mut m) i j x) (levels-64 s m0 m1 m2))
            (all? [g (iterator.range 0 8)]
              (= (array-ref m g) (array-ref k g)))))))))

(define (main) : i64
  (let
    [bad : i64 0]
    (for [i (iterator.range 0 12)]
      (for [j (iterator.range 0 12)]
        (+= bad (pair-cases i j))))
    (for [s (iterator.range 0 40)]
      (+= bad (number-cases s)))
    (io.println "{} differ" bad)
    (if (= bad 0)
      0
      1)))