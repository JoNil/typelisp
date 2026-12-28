;; Scans and reductions whose body keeps sixteen varying values live across the
;; combining step, more than there are vector registers in SSE2 and AVX2, for
;; every operation and lane width: the carry, the source and the result of the
;; step are spilled words. Each result is that of a scalar loop, at every length
;; from 0 to 37. Exits 42.
(import stdlib.iterator)

;; Sixteen values made from `x` and `y`. Both macros use all of them, paired
;; differently, so none can be dropped or combined before the step.
(defmacro (crowd [x : Expr] [y : Expr] [ty : type]) : Expr
  `(bit-xor
    (bit-xor
      (bit-xor
        (- (bit-xor ,x (cast 1 : ,ty)) (bit-xor ,y (cast 2 : ,ty)))
        (- (bit-xor ,x (cast 3 : ,ty)) (bit-xor ,y (cast 4 : ,ty))))
      (bit-xor
        (- (bit-xor ,x (cast 5 : ,ty)) (bit-xor ,y (cast 6 : ,ty)))
        (- (bit-xor ,x (cast 7 : ,ty)) (bit-xor ,y (cast 8 : ,ty)))))
    (bit-xor
      (bit-xor
        (- (bit-xor ,x (cast 9 : ,ty)) (bit-xor ,y (cast 10 : ,ty)))
        (- (bit-xor ,x (cast 11 : ,ty)) (bit-xor ,y (cast 12 : ,ty))))
      (bit-xor
        (- (bit-xor ,x (cast 13 : ,ty)) (bit-xor ,y (cast 14 : ,ty)))
        (- (bit-xor ,x (cast 15 : ,ty)) (bit-xor ,y (cast 16 : ,ty)))))))

(defmacro (crowd-again [x : Expr] [y : Expr] [ty : type]) : Expr
  `(-
    (-
      (-
        (bit-xor (bit-xor ,x (cast 1 : ,ty)) (bit-xor ,y (cast 16 : ,ty)))
        (bit-xor (bit-xor ,x (cast 3 : ,ty)) (bit-xor ,y (cast 14 : ,ty))))
      (-
        (bit-xor (bit-xor ,x (cast 5 : ,ty)) (bit-xor ,y (cast 12 : ,ty)))
        (bit-xor (bit-xor ,x (cast 7 : ,ty)) (bit-xor ,y (cast 10 : ,ty)))))
    (-
      (-
        (bit-xor (bit-xor ,x (cast 9 : ,ty)) (bit-xor ,y (cast 8 : ,ty)))
        (bit-xor (bit-xor ,x (cast 11 : ,ty)) (bit-xor ,y (cast 6 : ,ty))))
      (-
        (bit-xor (bit-xor ,x (cast 13 : ,ty)) (bit-xor ,y (cast 4 : ,ty)))
        (bit-xor (bit-xor ,x (cast 15 : ,ty)) (bit-xor ,y (cast 2 : ,ty)))))))

(define (scan-sum-i64
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (spmd-scan
    sum
    ([i : i64 0 n] [prefix : i64 (cast 9 : i64)])
    (crowd (array-ref a i) (array-ref b i) i64)
    (set!
      (array-ref out i)
      (- prefix (crowd-again (array-ref a i) (array-ref b i) i64)))))

(define (reduce-sum-i64 [a : (& (Slice i64))] [b : (& (Slice i64))] [n : i64])
  (:cold) : i64
  (spmd-reduce
    sum
    ([i : i64 0 n])
    (cast 9 : i64)
    (crowd (array-ref a i) (array-ref b i) i64)))

(define (scan-min-i64
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (spmd-scan
    min
    ([i : i64 0 n] [prefix : i64 (cast 9 : i64)])
    (crowd (array-ref a i) (array-ref b i) i64)
    (set!
      (array-ref out i)
      (- prefix (crowd-again (array-ref a i) (array-ref b i) i64)))))

(define (reduce-min-i64 [a : (& (Slice i64))] [b : (& (Slice i64))] [n : i64])
  (:cold) : i64
  (spmd-reduce
    min
    ([i : i64 0 n])
    (cast 9 : i64)
    (crowd (array-ref a i) (array-ref b i) i64)))

(define (scan-max-i64
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (spmd-scan
    max
    ([i : i64 0 n] [prefix : i64 (cast 9 : i64)])
    (crowd (array-ref a i) (array-ref b i) i64)
    (set!
      (array-ref out i)
      (- prefix (crowd-again (array-ref a i) (array-ref b i) i64)))))

(define (reduce-max-i64 [a : (& (Slice i64))] [b : (& (Slice i64))] [n : i64])
  (:cold) : i64
  (spmd-reduce
    max
    ([i : i64 0 n])
    (cast 9 : i64)
    (crowd (array-ref a i) (array-ref b i) i64)))

(define (scan-sum-i32
  [out : (&mut (Slice i32))]
  [a : (& (Slice i32))]
  [b : (& (Slice i32))]
  [n : i64])
  (:cold) : unit
  (spmd-scan
    sum
    ([i : i64 0 n] [prefix : i32 (cast 9 : i32)])
    (crowd (array-ref a i) (array-ref b i) i32)
    (set!
      (array-ref out i)
      (- prefix (crowd-again (array-ref a i) (array-ref b i) i32)))))

(define (reduce-sum-i32 [a : (& (Slice i32))] [b : (& (Slice i32))] [n : i64])
  (:cold) : i32
  (spmd-reduce
    sum
    ([i : i64 0 n])
    (cast 9 : i32)
    (crowd (array-ref a i) (array-ref b i) i32)))

(define (scan-min-i32
  [out : (&mut (Slice i32))]
  [a : (& (Slice i32))]
  [b : (& (Slice i32))]
  [n : i64])
  (:cold) : unit
  (spmd-scan
    min
    ([i : i64 0 n] [prefix : i32 (cast 9 : i32)])
    (crowd (array-ref a i) (array-ref b i) i32)
    (set!
      (array-ref out i)
      (- prefix (crowd-again (array-ref a i) (array-ref b i) i32)))))

(define (reduce-min-i32 [a : (& (Slice i32))] [b : (& (Slice i32))] [n : i64])
  (:cold) : i32
  (spmd-reduce
    min
    ([i : i64 0 n])
    (cast 9 : i32)
    (crowd (array-ref a i) (array-ref b i) i32)))

(define (scan-max-i32
  [out : (&mut (Slice i32))]
  [a : (& (Slice i32))]
  [b : (& (Slice i32))]
  [n : i64])
  (:cold) : unit
  (spmd-scan
    max
    ([i : i64 0 n] [prefix : i32 (cast 9 : i32)])
    (crowd (array-ref a i) (array-ref b i) i32)
    (set!
      (array-ref out i)
      (- prefix (crowd-again (array-ref a i) (array-ref b i) i32)))))

(define (reduce-max-i32 [a : (& (Slice i32))] [b : (& (Slice i32))] [n : i64])
  (:cold) : i32
  (spmd-reduce
    max
    ([i : i64 0 n])
    (cast 9 : i32)
    (crowd (array-ref a i) (array-ref b i) i32)))

(define (scan-any
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (spmd-scan
    any
    ([i : i64 0 n] [prefix : bool false])
    (> (crowd (array-ref a i) (array-ref b i) i64) (array-ref b 39))
    (set!
      (array-ref out i)
      (if prefix
        (crowd-again (array-ref a i) (array-ref b i) i64)
        (- (array-ref a i) (array-ref b i))))))

(define (scan-all
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (spmd-scan
    all
    ([i : i64 0 n] [prefix : bool true])
    (< (crowd (array-ref a i) (array-ref b i) i64) (array-ref b 39))
    (set!
      (array-ref out i)
      (if prefix
        (crowd-again (array-ref a i) (array-ref b i) i64)
        (- (array-ref a i) (array-ref b i))))))

;; The limit in `b[39]` puts the first lane that decides the prefix at `at`.
(define (suite-bools)
  (:cold) : bool
  (let
    [a : (Array i64 40) (make-array i64 40)]
    [b : (Array i64 40) (make-array i64 40)]
    [out : (Array i64 40) (make-array i64 40)]
    (for [n (iterator.range 0 38)]
      (for [at (iterator.range 0 39)]
        (for [i (iterator.range 0 39)]
          (set! (array-ref a i) (+ i 1))
          (set! (array-ref b i) (* i 3)))
        (for [all? (iterator.range 0 2)]
          (let
            [v : i64 (crowd (array-ref a at) (array-ref b at) i64)]
            [state : bool (= all? 1)]
            (set!
              (array-ref b 39)
              (if (= all? 1)
                v
                (- v 1)))
            (if (= all? 1)
              (scan-all (&mut out) (& a) (& b) n)
              (scan-any (&mut out) (& a) (& b) n))
            (for [i (iterator.range 0 n)]
              (let
                [x : i64 (array-ref a i)]
                [y : i64 (array-ref b i)]
                [c : i64 (crowd x y i64)]
                (set!
                  state
                  (if (= all? 1)
                    (and state (< c (array-ref b 39)))
                    (or state (> c (array-ref b 39)))))
                (unless
                  (=
                    (array-ref out i)
                    (if state
                      (crowd-again x y i64)
                      (- x y)))
                  (return false))))))))
    true))

(defmacro (define-suite
  [suite : Expr]
  [scan : Expr]
  [reduce : Expr]
  [step : Expr]
  [ty : type]) : Decls
  `(begin
    (define (,suite)
      (:cold) : bool
      (let
        [a : (Array ,ty 40) (make-array ,ty 40)]
        [b : (Array ,ty 40) (make-array ,ty 40)]
        [out : (Array ,ty 40) (make-array ,ty 40)]
        (for [i (iterator.range 0 40)]
          (set! (array-ref a i) (cast (- (* i 7919) (* i (* i 1301))) : ,ty))
          (set! (array-ref b i) (cast (- 50000 (* i 3571)) : ,ty)))
        (for [n (iterator.range 0 38)]
          (let
            [acc : ,ty (cast 9 : ,ty)]
            (for [i (iterator.range 0 40)]
              (set! (array-ref out i) (cast 77 : ,ty)))
            (,scan (&mut out) (& a) (& b) n)
            (for [i (iterator.range 0 40)]
              (let
                [x : ,ty (array-ref a i)]
                [y : ,ty (array-ref b i)]
                (if (< i n)
                  (begin
                    (set! acc (,step acc (crowd x y ,ty)))
                    (unless
                      (= (array-ref out i) (- acc (crowd-again x y ,ty)))
                      (return false)))
                  (unless (= (array-ref out i) (cast 77 : ,ty)) (return false)))))
            (unless (= (,reduce (& a) (& b) n) acc) (return false))))
        true))))

(defmacro (plus [a : Expr] [b : Expr]) : Expr
  `(+ ,a ,b))

(defmacro (lesser [a : Expr] [b : Expr]) : Expr
  `(let
    [l ,a]
    [r ,b]
    (if (< l r)
      l
      r)))

(defmacro (greater [a : Expr] [b : Expr]) : Expr
  `(let
    [l ,a]
    [r ,b]
    (if (> l r)
      l
      r)))

(define-suite suite-sum-i64 scan-sum-i64 reduce-sum-i64 plus i64)

(define-suite suite-min-i64 scan-min-i64 reduce-min-i64 lesser i64)

(define-suite suite-max-i64 scan-max-i64 reduce-max-i64 greater i64)

(define-suite suite-sum-i32 scan-sum-i32 reduce-sum-i32 plus i32)

(define-suite suite-min-i32 scan-min-i32 reduce-min-i32 lesser i32)

(define-suite suite-max-i32 scan-max-i32 reduce-max-i32 greater i32)

(define (main) : i64
  (cond
    [(not (suite-sum-i64)) 1]
    [(not (suite-min-i64)) 2]
    [(not (suite-max-i64)) 3]
    [(not (suite-sum-i32)) 4]
    [(not (suite-min-i32)) 5]
    [(not (suite-max-i32)) 6]
    [(not (suite-bools)) 7]
    [else 42]))