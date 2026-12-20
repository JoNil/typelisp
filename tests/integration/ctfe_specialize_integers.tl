(import comptime_layout_imported_dep as dep)

(defstruct Pair
  (x i64))

;; The i64 parameter supplies the same context as the checked and runtime
;; bindings. Keep the two generic calls distinct from the ordinary fold.
(define (generic [comptime n : i64]) : i64
  n)

(defmacro (agree [f : Expr] [want : Expr] [value : Expr]) : Expr
  `(let
    [rt : i64 ,value]
    [ct : i64 (comptime ,value)]
    [bare : i64 (,f ,value)]
    [wrapped : i64 (,f (comptime ,value))]
    (and (= rt ,want) (= ct rt) (= bare rt) (= wrapped rt))))

(define (main) : i64
  (unless (agree generic 1 (+ 2 (shr (bit-not 0) (ann 3 : u8)))) (return 1))
  (unless
    (agree generic 2147483650 (+ 2 (shl (+ 1 0) (ann 31 : u8))))
    (return 2))
  (unless (agree generic 130 (+ 2 (shl 1 (ann 7 : i8)))) (return 3))
  (unless
    (agree generic 2147483650 (+ (shl (+ 1 0) (ann 31 : u8)) (ann 2 : i64)))
    (return 4))
  (unless (agree generic 130 (+ (shl 1 (ann 7 : i8)) (ann 2 : i64))) (return 5))
  (unless
    (agree
      generic
      128
      (cast
        (match 0
          [0 (shl 1 (ann 7 : i8))]
          [_ 0])
        : i64))
    (return 6))
  (unless
    (agree generic -126 (cast (ann (+ 2 (shl 1 (ann 7 : i8))) : i8) : i64))
    (return 7))
  (unless
    (agree
      generic
      -2147483646
      (cast (ann (+ 2 (shl (+ 1 0) (ann 31 : u8))) : i32) : i64))
    (return 8))
  ;; The i64 probe for the shift must be discarded when its i8 peer forces
  ;; a retry. The following wide call must still specialize at i64.
  (let
    [rt : i8 (+ (shl 1 (ann 7 : i8)) (ann 2 : i8))]
    [ct (comptime (+ (shl 1 (ann 7 : i8)) (ann 2 : i8)))]
    [wrapped (generic (comptime (+ (shl 1 (ann 7 : i8)) (ann 2 : i8))))]
    (unless (and (= rt -126) (= ct (cast rt : i64)) (= wrapped ct)) (return 9)))
  (unless
    (agree generic 131 (+ (shl 1 (ann 7 : i8)) (ann 3 : i64)))
    (return 10))
  ;; Even the untaken branch must typecheck for the match to retain its
  ;; checked shift width. Exercise local and imported field resolution.
  (unless
    (agree
      generic
      128
      (if true
        (cast
          (match 0
            [0 (shl 1 (ann 7 : i8))]
            [_ 0])
          : i64)
        (let
          [p (make-array Pair 1)]
          [j (array-ref p 0)]
          j.x)))
    (return 11))
  (unless
    (agree
      generic
      128
      (if true
        (cast
          (match 0
            [0 (shl 1 (ann 7 : i8))]
            [_ 0])
          : i64)
        (let
          [p (make-array dep.Point 1)]
          [j (array-ref p 0)]
          j.x)))
    (return 12))
  42)