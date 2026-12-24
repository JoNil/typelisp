;; C449: the six compares of i64, f32 and f64 lanes on every pair of seven
;; values: NaN, both zeros and both infinities, and integers whose halves order
;; them the other way. Each kernel runs at the lengths 0 to 49, so the pairs pass
;; through full gangs and tails, and every result is that of a scalar loop. Exits
;; 42.
(define pairs : i64
  49)

;; A bit for each compare that holds.
(defmacro (holds [x : Expr] [y : Expr] [ty : type]) : Expr
  `(+
    (+
      (+
        (if (= ,x ,y)
          (cast 1 : ,ty)
          (cast 0 : ,ty))
        (if (!= ,x ,y)
          (cast 2 : ,ty)
          (cast 0 : ,ty)))
      (+
        (if (< ,x ,y)
          (cast 4 : ,ty)
          (cast 0 : ,ty))
        (if (<= ,x ,y)
          (cast 8 : ,ty)
          (cast 0 : ,ty))))
    (+
      (if (> ,x ,y)
        (cast 16 : ,ty)
        (cast 0 : ,ty))
      (if (>= ,x ,y)
        (cast 32 : ,ty)
        (cast 0 : ,ty)))))

(defmacro (compare-suite [kernel : Expr] [suite : Expr] [ty : type]) : Decls
  `(begin
    (define (,kernel
      [out : (&mut (Slice ,ty))]
      [a : (& (Slice ,ty))]
      [b : (& (Slice ,ty))]
      [n : i64])
      (:cold) : unit
      (foreach
        ([i : i64 0 n])
        (set! (array-ref out i) (holds (array-ref a i) (array-ref b i) ,ty))))
    ;; Also false for an element written past the range.
    (define (,suite [values : (& (Slice ,ty))]) : bool
      (let
        [a : (Array ,ty 49) (make-array ,ty 49)]
        [b : (Array ,ty 49) (make-array ,ty 49)]
        [out : (Array ,ty 49) (make-array ,ty 49)]
        [ok : bool true]
        [j : i64 0]
        [n : i64 0]
        (while (< j pairs)
          (set! (array-ref a j) (array-ref values (/ j 7)))
          (set! (array-ref b j) (array-ref values (% j 7)))
          (set! j (+ j 1)))
        (while (<= n pairs)
          (,kernel (&mut out) (& a) (& b) n)
          (set! j 0)
          (while (< j pairs)
            (when
              (!=
                (array-ref out j)
                (if (< j n)
                  (holds (array-ref a j) (array-ref b j) ,ty)
                  (cast 0 : ,ty)))
              (set! ok false))
            (set! (array-ref out j) (cast 0 : ,ty))
            (set! j (+ j 1)))
          (set! n (+ n 1)))
        ok))))

(compare-suite compare-i64 suite-i64 i64)

(compare-suite compare-f32 suite-f32 f32)

(compare-suite compare-f64 suite-f64 f64)

(define (main) : i64
  (let
    [zero : f64 0.0]
    [ints : (Array i64 7)
      (array
        -9223372036854775807
        -1
        0
        0x7fffffff
        0x80000001
        0x100000000
        9223372036854775807)]
    [doubles : (Array f64 7)
      (array (/ zero zero) (/ -1.0 zero) -1.5 -0.0 0.0 1.5 (/ 1.0 zero))]
    [singles : (Array f32 7) (make-array f32 7)]
    [j : i64 0]
    (while (< j 7)
      (set! (array-ref singles j) (cast (array-ref doubles j) : f32))
      (set! j (+ j 1)))
    (cond
      [(not (suite-i64 (& ints))) 1]
      [(not (suite-f32 (& singles))) 2]
      [(not (suite-f64 (& doubles))) 3]
      [else 42])))