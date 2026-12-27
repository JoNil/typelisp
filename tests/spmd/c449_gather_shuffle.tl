;; C449: gathers and shuffles in vector registers. For each 32- and 64-bit
;; element type a gather by an index vector, by a computed index and by lane
;; offsets, and shuffles whose selectors reverse, repeat and stay below the
;; tail; the same with every register taken, with the index vector, the pointers
;; and a shuffle's operands used again after it; and gathers from an array that
;; an outer loop replaces. Every result is that of a scalar loop. Exits 42.
(import stdlib.iterator)

(define slots : i64
  80)

(define (mix [j : i64] [k : i64]) : i64
  (let
    [x : i64 (* (+ j k) 0x1e3779b97f4a7c15)]
    (bit-xor x (shr x 29))))

;; The active lanes of the gang at `first` in a loop to `n`; 1 past the loop.
(define (active-lanes [first : i64] [gang : i64] [n : i64]) : i64
  (cond [(<= (+ first gang) n) gang] [(< first n) (- n first)] [else 1]))

;; The lanes of a gang, `per-word` for each 64 bits.
(define (gang-lanes [per-word : i64]) : i64
  (let
    [count (make-array i64 1)]
    (foreach ([i : i64 0 1]) (set! (array-ref count i) (program-count)))
    (if (= (array-ref count 0) 1)
      1
      (* (array-ref count 0) per-word))))

;; `g` below thirteen different values of `x` and `y`, which wait for it.
(defmacro (crowded-sum [x : Expr] [y : Expr] [g : Expr] [ty : type]) : Expr
  `(-
    (+ ,x (+ ,y (cast 1 : ,ty)))
    (-
      (+ ,x (+ ,y (cast 2 : ,ty)))
      (-
        (+ ,x (+ ,y (cast 3 : ,ty)))
        (-
          (+ ,x (+ ,y (cast 4 : ,ty)))
          (-
            (+ ,x (+ ,y (cast 5 : ,ty)))
            (-
              (+ ,x (+ ,y (cast 6 : ,ty)))
              (-
                (+ ,x (+ ,y (cast 7 : ,ty)))
                (-
                  (+ ,x (+ ,y (cast 8 : ,ty)))
                  (-
                    (+ ,x (+ ,y (cast 9 : ,ty)))
                    (-
                      (+ ,x (+ ,y (cast 10 : ,ty)))
                      (-
                        (+ ,x (+ ,y (cast 11 : ,ty)))
                        (-
                          (+ ,x (+ ,y (cast 12 : ,ty)))
                          (- (+ ,x (+ ,y (cast 13 : ,ty))) ,g))))))))))))))

;; The table a gather reads is a new array for each round.
(define (replaced [out : (&mut (Slice i64))] [ix : (& (Slice i64))] [n : i64])
  (:cold) : unit
  (let
    [table : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    [k : i64 0]
    (while (< k 5)
      (set! table (__tl_make-array i64 (+ 64 (* k 1000))))
      (for [j (iterator.range 0 64)]
        (set! (array-ref table j) (* j (+ k 1))))
      (foreach
        ([i : i64 0 n])
        (set!
          (array-ref out i)
          (+ (array-ref out i) (array-ref table (array-ref ix i)))))
      (set! k (+ k 1)))))

(define (suite-replaced) : bool
  (let
    [ix : (Array i64 80) (make-array i64 80)]
    [out : (Array i64 80) (make-array i64 80)]
    (for [j (iterator.range 0 slots)]
      (set! (array-ref ix j) (bit-and (mix j 7) 63)))
    (replaced (&mut out) (& ix) 79)
    (all? [j (iterator.range 0 slots)]
      (=
        (array-ref out j)
        (if (< j 79)
          (* (array-ref ix j) 15)
          0)))))

(defmacro (type-suite
  [gather : Expr]
  [offsets : Expr]
  [shuffle : Expr]
  [per-word : Expr]
  [crowded : Expr]
  [suite : Expr]
  [ty : type]) : Decls
  `(begin
    (define (,gather
      [out : (&mut (Slice ,ty))]
      [a : (& (Slice ,ty))]
      [ix : (& (Slice i64))]
      [n : i64])
      (:cold) : unit
      (foreach
        ([i : i64 0 n])
        (set!
          (array-ref out i)
          (+
            (array-ref a (array-ref ix i))
            (array-ref a (- 79 (bit-and (* (array-ref ix i) 3) 63)))))))
    ;; The offsets of a gang's lanes come from the first elements of `off`.
    (define (,offsets
      [out : (&mut (Slice ,ty))]
      [a : (& (Slice ,ty))]
      [off : (& (Slice i64))]
      [n : i64])
      (:cold) : unit
      (foreach
        ([i : i64 0 n])
        (set!
          (array-ref out i)
          (array-ref a (+ i (array-ref off (program-index)))))))
    (define (,shuffle
      [out : (&mut (Slice ,ty))]
      [a : (& (Slice ,ty))]
      [ix : (& (Slice i64))]
      [n : i64])
      (:cold) : unit
      (foreach
        ([i : i64 0 n])
        (set!
          (array-ref out i)
          (+ (spmd-shuffle (array-ref a i) (array-ref ix i)) (array-ref a i)))))
    ;; Thirteen vectors and ten pointers live across the gathers and the shuffle.
    (define (,crowded
      [out : (&mut (Slice ,ty))]
      [a : (& (Slice ,ty))]
      [b : (& (Slice ,ty))]
      [ix : (& (Slice i64))]
      [iy : (& (Slice i64))]
      [sel : (& (Slice i64))]
      [n : i64]
      [u : i64]
      [v : i64])
      (:cold) : i64
      (let
        [w : i64 (+ u (* v 3))]
        [x : i64 (bit-xor u v)]
        [y : i64 (- v u)]
        [z : i64 (* (+ u 7) (+ v 5))]
        (foreach
          ([i : i64 0 n])
          (set!
            (array-ref out i)
            (crowded-sum
              (array-ref a i)
              (array-ref b i)
              (+
                (+
                  (+
                    (array-ref a (array-ref ix i))
                    (array-ref b (array-ref iy i)))
                  (spmd-shuffle
                    (- (array-ref a i) (array-ref b i))
                    (array-ref sel i)))
                (+
                  (array-ref b (- 79 (array-ref ix i)))
                  (array-ref a (- 79 (array-ref iy i)))))
              ,ty)))
        (+ (+ (+ u v) (* w 3)) (+ (bit-xor x y) z))))
    (define (,suite) : bool
      (let
        [a : (Array ,ty 80) (make-array ,ty 80)]
        [b : (Array ,ty 80) (make-array ,ty 80)]
        [p : (Array ,ty 80) (make-array ,ty 80)]
        [q : (Array ,ty 80) (make-array ,ty 80)]
        [r : (Array ,ty 80) (make-array ,ty 80)]
        [c : (Array ,ty 80) (make-array ,ty 80)]
        [ix : (Array i64 80) (make-array i64 80)]
        [iy : (Array i64 80) (make-array i64 80)]
        [off : (Array i64 80) (make-array i64 80)]
        [sel : (Array i64 80) (make-array i64 80)]
        [old : ,ty (cast 77 : ,ty)]
        [ok : bool true]
        [j : i64 0]
        [n : i64 0]
        [gang : i64 (gang-lanes ,per-word)]
        ;; Small whole numbers, so that sums of floats are exact.
        (while (< j slots)
          (set! (array-ref a j) (cast (bit-and (mix j 1) 1023) : ,ty))
          (set! (array-ref b j) (cast (bit-and (mix j 1000) 1023) : ,ty))
          (set! (array-ref ix j) (bit-and (mix j 7) 63))
          (set! (array-ref iy j) (+ 16 (bit-and (mix j 70) 63)))
          ;; Negative for most lanes, but never below the array's first element.
          (set! (array-ref off j) (- (bit-and (mix j 3) 15) j))
          (set! j (+ j 1)))
        (while (<= n 64)
          (set! j 0)
          (while (< j slots)
            (set! (array-ref p j) old)
            (set! (array-ref q j) old)
            (set! (array-ref r j) old)
            (set! (array-ref c j) old)
            (set!
              (array-ref sel j)
              (% (array-ref ix j) (active-lanes (- j (% j gang)) gang n)))
            (set! j (+ j 1)))
          (,gather (&mut p) (& a) (& ix) n)
          (,offsets (&mut q) (& a) (& off) n)
          (,shuffle (&mut r) (& a) (& sel) n)
          (when
            (!=
              (,crowded (&mut c) (& a) (& b) (& ix) (& iy) (& sel) n 11 n)
              (+
                (+ (+ 11 n) (* (+ 11 (* n 3)) 3))
                (+ (bit-xor (bit-xor 11 n) (- n 11)) (* 18 (+ n 5)))))
            (set! ok false))
          (set! j 0)
          (while (< j slots)
            (let
              [x : i64 (array-ref ix j)]
              [y : i64 (array-ref iy j)]
              [from : i64 (+ (- j (% j gang)) (array-ref sel j))]
              (if (< j n)
                (when
                  (or
                    (!=
                      (array-ref p j)
                      (+
                        (array-ref a x)
                        (array-ref a (- 79 (bit-and (* x 3) 63)))))
                    (!=
                      (array-ref q j)
                      (array-ref a (+ j (array-ref off (% j gang)))))
                    (!= (array-ref r j) (+ (array-ref a from) (array-ref a j)))
                    (!=
                      (array-ref c j)
                      (crowded-sum
                        (array-ref a j)
                        (array-ref b j)
                        (+
                          (+ (array-ref a x) (array-ref b y))
                          (+
                            (+ (array-ref b (- 79 x)) (array-ref a (- 79 y)))
                            (- (array-ref a from) (array-ref b from))))
                        ,ty)))
                  (set! ok false))
                (when
                  (or
                    (!= (array-ref p j) old)
                    (!= (array-ref q j) old)
                    (!= (array-ref r j) old)
                    (!= (array-ref c j) old))
                  (set! ok false))))
            (set! j (+ j 1)))
          (set! n (+ n 1)))
        ok))))

(type-suite gather-i32 offsets-i32 shuffle-i32 2 crowded-i32 suite-i32 i32)

(type-suite gather-u32 offsets-u32 shuffle-u32 2 crowded-u32 suite-u32 u32)

(type-suite gather-i64 offsets-i64 shuffle-i64 1 crowded-i64 suite-i64 i64)

(type-suite gather-u64 offsets-u64 shuffle-u64 1 crowded-u64 suite-u64 u64)

(type-suite gather-f32 offsets-f32 shuffle-f32 2 crowded-f32 suite-f32 f32)

(type-suite gather-f64 offsets-f64 shuffle-f64 1 crowded-f64 suite-f64 f64)

(define (main) : i64
  (if (and
    (suite-replaced)
    (suite-i32)
    (suite-u32)
    (suite-i64)
    (suite-u64)
    (suite-f32)
    (suite-f64))
    42
    1))