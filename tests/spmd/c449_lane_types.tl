;; C449: lanes of every integer width and of `bool` in vector registers. For each
;; integer type a products, shifts and bit operations kernel, and one with masked
;; stores under `and`, `or` and a nested `if`; `bool` lanes compared, selected and
;; stored under a mask; folds and scans of i32 and i64, and lane identities. Every
;; result is that of a scalar loop. Exits 42.
(define slots : i64
  150)

;; Values with every bit in use; `k` keeps the operands of a kernel apart.
(define (mix [j : i64] [k : i64]) : i64
  (let
    [x : i64 (* (+ j k) 0x1e3779b97f4a7c15)]
    (bit-xor x (shr x 29))))

(defmacro (combine [x : Expr] [y : Expr] [ty : type]) : Expr
  `(bit-xor
    (+ (* ,x ,y) (shl ,x (bit-and ,y (cast 7 : ,ty))))
    (- (shr ,x (bit-and ,y (cast 7 : ,ty))) (bit-or ,x (bit-and ,y ,x)))))

;; The value stored for lane `x`, `y` over `old`.
(defmacro (choose [x : Expr] [y : Expr] [old : Expr] [ty : type]) : Expr
  `(if (or (< ,x ,y) (= (bit-and ,x (cast 3 : ,ty)) (cast 0 : ,ty)))
    (if (and
      (> ,y (cast 5 : ,ty))
      (!= (bit-and ,y (cast 1 : ,ty)) (cast 0 : ,ty)))
      (+ ,x ,y)
      ,old)
    (- ,y ,x)))

(defmacro (type-suite [arith : Expr] [masked : Expr] [suite : Expr] [ty : type]) : Decls
  `(begin
    (define (,arith
      [out : (&mut (Slice ,ty))]
      [a : (& (Slice ,ty))]
      [b : (& (Slice ,ty))]
      [n : i64])
      (:cold) : unit
      (foreach
        ([i : i64 0 n])
        (set! (array-ref out i) (combine (array-ref a i) (array-ref b i) ,ty))))
    (define (,masked
      [out : (&mut (Slice ,ty))]
      [a : (& (Slice ,ty))]
      [b : (& (Slice ,ty))]
      [n : i64])
      (:cold) : unit
      (foreach
        ([i : i64 0 n])
        (if (or
          (< (array-ref a i) (array-ref b i))
          (= (bit-and (array-ref a i) (cast 3 : ,ty)) (cast 0 : ,ty)))
          (when
            (and
              (> (array-ref b i) (cast 5 : ,ty))
              (!= (bit-and (array-ref b i) (cast 1 : ,ty)) (cast 0 : ,ty)))
            (set! (array-ref out i) (+ (array-ref a i) (array-ref b i))))
          (set! (array-ref out i) (- (array-ref b i) (array-ref a i))))))
    (define (,suite) : bool
      (let
        [a : (Array ,ty 150) (make-array ,ty 150)]
        [b : (Array ,ty 150) (make-array ,ty 150)]
        [p : (Array ,ty 150) (make-array ,ty 150)]
        [q : (Array ,ty 150) (make-array ,ty 150)]
        [old : ,ty (cast 77 : ,ty)]
        [ok : bool true]
        [j : i64 0]
        [n : i64 0]
        (while (< j slots)
          (set! (array-ref a j) (cast (mix j 1) : ,ty))
          (set! (array-ref b j) (cast (mix j 1000) : ,ty))
          (set! j (+ j 1)))
        (while (<= n slots)
          (set! j 0)
          (while (< j slots)
            (set! (array-ref p j) old)
            (set! (array-ref q j) old)
            (set! j (+ j 1)))
          (,arith (&mut p) (& a) (& b) n)
          (,masked (&mut q) (& a) (& b) n)
          (set! j 0)
          (while (< j slots)
            (let
              [x : ,ty (array-ref a j)]
              [y : ,ty (array-ref b j)]
              (when
                (or
                  (!=
                    (array-ref p j)
                    (if (< j n)
                      (combine x y ,ty)
                      old))
                  (!=
                    (array-ref q j)
                    (if (< j n)
                      (choose x y old ,ty)
                      old)))
                (set! ok false)))
            (set! j (+ j 1)))
          (set! n (+ n 15)))
        ok))))

(type-suite arith-i8 masked-i8 suite-i8 i8)

(type-suite arith-u8 masked-u8 suite-u8 u8)

(type-suite arith-i16 masked-i16 suite-i16 i16)

(type-suite arith-u16 masked-u16 suite-u16 u16)

(type-suite arith-i32 masked-i32 suite-i32 i32)

(type-suite arith-u32 masked-u32 suite-u32 u32)

(type-suite arith-i64 masked-i64 suite-i64 i64)

(type-suite arith-u64 masked-u64 suite-u64 u64)

(define (bools
  [out : (&mut (Slice bool))]
  [a : (& (Slice bool))]
  [b : (& (Slice bool))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (array-ref a i)
      (when
        (or (= (array-ref a i) (array-ref b i)) (array-ref b i))
        (set! (array-ref out i) (!= (array-ref a i) (array-ref b i))))
      (set! (array-ref out i) (array-ref b i)))))

(define (suite-bool) : bool
  (let
    [a : (Array bool 150) (make-array bool 150)]
    [b : (Array bool 150) (make-array bool 150)]
    [out : (Array bool 150) (make-array bool 150)]
    [ok : bool true]
    [j : i64 0]
    [n : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (= (bit-and (mix j 1) 1) 1))
      (set! (array-ref b j) (= (bit-and (mix j 9) 1) 1))
      (set! j (+ j 1)))
    (while (<= n slots)
      (set! j 0)
      (while (< j slots)
        (set! (array-ref out j) true)
        (set! j (+ j 1)))
      (bools (&mut out) (& a) (& b) n)
      (set! j 0)
      (while (< j slots)
        (let
          [x : bool (array-ref a j)]
          [y : bool (array-ref b j)]
          (when
            (!=
              (array-ref out j)
              (if (< j n)
                (if x
                  (not y)
                  y)
                true))
            (set! ok false)))
        (set! j (+ j 1)))
      (set! n (+ n 15)))
    ok))

(define (folds-i32
  [out : (&mut (Slice i32))]
  [a : (& (Slice i32))]
  [n : i64]
  [k : i64])
  (:cold) : i32
  (cond
    [(= k 0)
      (spmd-scan
        sum
        ([i : i64 0 n] [z : i32 (cast 3 : i32)])
        (array-ref a i)
        (set! (array-ref out i) z))
      (spmd-reduce sum ([i : i64 0 n]) (cast 3 : i32) (array-ref a i))]
    [(= k 1)
      (spmd-scan
        min
        ([i : i64 0 n] [z : i32 (cast 3 : i32)])
        (array-ref a i)
        (set! (array-ref out i) z))
      (spmd-reduce min ([i : i64 0 n]) (cast 3 : i32) (array-ref a i))]
    [else
      (spmd-scan
        max
        ([i : i64 0 n] [z : i32 (cast 3 : i32)])
        (array-ref a i)
        (set! (array-ref out i) z))
      (spmd-reduce max ([i : i64 0 n]) (cast 3 : i32) (array-ref a i))]))

(define (folds-i64
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [n : i64]
  [k : i64])
  (:cold) : i64
  (cond
    [(= k 0)
      (spmd-scan
        sum
        ([i : i64 0 n] [z : i64 (cast 3 : i64)])
        (array-ref a i)
        (set! (array-ref out i) z))
      (spmd-reduce sum ([i : i64 0 n]) (cast 3 : i64) (array-ref a i))]
    [(= k 1)
      (spmd-scan
        min
        ([i : i64 0 n] [z : i64 (cast 3 : i64)])
        (array-ref a i)
        (set! (array-ref out i) z))
      (spmd-reduce min ([i : i64 0 n]) (cast 3 : i64) (array-ref a i))]
    [else
      (spmd-scan
        max
        ([i : i64 0 n] [z : i64 (cast 3 : i64)])
        (array-ref a i)
        (set! (array-ref out i) z))
      (spmd-reduce max ([i : i64 0 n]) (cast 3 : i64) (array-ref a i))]))

(defmacro (fold-suite [folds : Expr] [suite : Expr] [ty : type]) : Decls
  `(begin
    (define (,suite) : bool
      (let
        [a : (Array ,ty 150) (make-array ,ty 150)]
        [out : (Array ,ty 150) (make-array ,ty 150)]
        [ok : bool true]
        [j : i64 0]
        [n : i64 0]
        [k : i64 0]
        (while (< j slots)
          (set! (array-ref a j) (cast (mix j 5) : ,ty))
          (set! j (+ j 1)))
        (while (< k 3)
          (set! n 0)
          (while (<= n slots)
            (let
              [total : ,ty (,folds (&mut out) (& a) n k)]
              [want : ,ty (cast 3 : ,ty)]
              (set! j 0)
              (while (< j n)
                (let
                  [x : ,ty (array-ref a j)]
                  (set!
                    want
                    (cond
                      [(= k 0) (+ want x)]
                      [(= k 1)
                        (if (< x want)
                          x
                          want)]
                      [else
                        (if (> x want)
                          x
                          want)])))
                (when (!= (array-ref out j) want) (set! ok false))
                (set! j (+ j 1)))
              (when (!= total want) (set! ok false)))
            (set! n (+ n 15)))
          (set! k (+ k 1)))
        ok))))

(fold-suite folds-i32 suite-folds-i32 i32)

(fold-suite folds-i64 suite-folds-i64 i64)

;; A lane's number is its index less that of its gang's first lane.
(define (lanes [out : (&mut (Slice i64))] [a : (& (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (+
        (* i 3)
        (if (> (array-ref a i) 0)
          (- i (program-index))
          i)))))

(define (suite-lanes) : bool
  (let
    [a : (Array i64 150) (make-array i64 150)]
    [out : (Array i64 150) (make-array i64 150)]
    [ok : bool true]
    [j : i64 0]
    (while (< j slots)
      (set! (array-ref a j) (mix j 2))
      (set! j (+ j 1)))
    (lanes (&mut out) (& a) 149)
    (set! j 0)
    (while (< j 149)
      (let
        [first : i64 (- (array-ref out j) (* j 3))]
        ;; The gang is 1, 2, 4 or 8 lanes wide.
        (when
          (if (> (array-ref a j) 0)
            (or (> first j) (< first (- j 7)))
            (!= first j))
          (set! ok false)))
      (set! j (+ j 1)))
    (and ok (= (array-ref out 149) 0))))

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
    [(not (suite-bool)) 9]
    [(not (suite-folds-i32)) 10]
    [(not (suite-folds-i64)) 11]
    [(not (suite-lanes)) 12]
    [else 42]))