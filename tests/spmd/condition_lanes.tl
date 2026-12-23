;; Conditions of a `foreach` whose lanes disagree, against the scalar loop.
;;
;; `shape` runs one condition in a `foreach` and in a scalar loop. The numbers
;; change the answer of every operand from one index to the next, so a gang holds
;; lanes for both sides. The lengths cover an empty range, a tail alone, whole
;; gangs, and gangs with a tail.
(import stdlib.io)
(import stdlib.iterator)

(define failures : i64
  0)
(define checks : i64
  0)

;; The condition picks a branch that writes, a value, and a stored bool that a
;; later branch reads.
(defmacro (shape [run : Expr] [test : Expr]) : Decls
  `(define (,run
    [wide : bool]
    [xs : (& xs (Slice i64))]
    [out : (&mut out (Slice i64))]
    [n : i64]
    [flag : bool]) : unit
    (if wide
      (foreach
        ([i : i64 0 n])
        (let
          [x : i64 (array-ref xs i)]
          [stored : bool (,test x flag)]
          (if (,test x flag)
            (set! (array-ref out i) (+ x 1000))
            (set! (array-ref out i) (- 0 x)))
          (when
            (and stored (> x 4))
            (set!
              (array-ref out i)
              (if (,test x flag)
                (* x 3)
                0)))))
      (for [i (iterator.range 0 n)]
        (let
          [x : i64 (array-ref xs i)]
          [stored : bool (,test x flag)]
          (if (,test x flag)
            (set! (array-ref out i) (+ x 1000))
            (set! (array-ref out i) (- 0 x)))
          (when
            (and stored (> x 4))
            (set!
              (array-ref out i)
              (if (,test x flag)
                (* x 3)
                0))))))))

(defmacro (and-2-test [x : Expr] [_flag : Expr]) : Expr
  `(and (> ,x 3) (< ,x 9)))

(shape and-2 and-2-test)

(defmacro (and-3-test [x : Expr] [_flag : Expr]) : Expr
  `(and (> ,x 1) (!= ,x 5) (< ,x 11)))

(shape and-3 and-3-test)

(defmacro (or-2-test [x : Expr] [_flag : Expr]) : Expr
  `(or (< ,x 3) (> ,x 9)))

(shape or-2 or-2-test)

(defmacro (or-3-test [x : Expr] [_flag : Expr]) : Expr
  `(or (< ,x 2) (= ,x 6) (> ,x 10)))

(shape or-3 or-3-test)

(defmacro (not-and-test [x : Expr] [_flag : Expr]) : Expr
  `(not (and (> ,x 3) (< ,x 9))))

(shape not-and not-and-test)

(defmacro (not-or-test [x : Expr] [_flag : Expr]) : Expr
  `(not (or (< ,x 3) (> ,x 9))))

(shape not-or not-or-test)

(defmacro (and-of-or-test [x : Expr] [_flag : Expr]) : Expr
  `(and (or (< ,x 4) (> ,x 8)) (not (= ,x 2))))

(shape and-of-or and-of-or-test)

(defmacro (or-of-and-test [x : Expr] [_flag : Expr]) : Expr
  `(or (and (> ,x 2) (< ,x 5)) (and (> ,x 7) (not (= ,x 10)))))

(shape or-of-and or-of-and-test)

(defmacro (if-in-if-test [x : Expr] [_flag : Expr]) : Expr
  `(if (> ,x 6)
    (< ,x 10)
    (or (= ,x 1) (= ,x 4))))

(shape if-in-if if-in-if-test)

(defmacro (deep-test [x : Expr] [_flag : Expr]) : Expr
  `(or
    (and (> ,x 1) (not (or (= ,x 3) (= ,x 7))))
    (if (< ,x 1)
      (not (= ,x -1))
      (and (> ,x 6) (< ,x 8)))))

(shape deep deep-test)

;; Uniform operands, alone and next to varying ones.
(defmacro (uniform-test [_x : Expr] [flag : Expr]) : Expr
  `,flag)

(shape uniform uniform-test)

(defmacro (uniform-first-test [x : Expr] [flag : Expr]) : Expr
  `(and ,flag (> ,x 5)))

(shape uniform-first uniform-first-test)

(defmacro (uniform-last-test [x : Expr] [flag : Expr]) : Expr
  `(or (> ,x 5) (not ,flag)))

(shape uniform-last uniform-last-test)

(defmacro (uniform-nested-test [x : Expr] [flag : Expr]) : Expr
  `(or (and ,flag (< ,x 5)) (and (not ,flag) (> ,x 8))))

(shape uniform-nested uniform-nested-test)

;; The second operand reads past the end of `short` in the lanes that the first
;; operand turns away, and those lanes must not trap.
(define (guarded
  [wide : bool]
  [xs : (& xs (Slice i64))]
  [out : (&mut out (Slice i64))]
  [n : i64]
  [_flag : bool]) : unit
  (let
    [short : (Array i64 7) (array 3 0 8 0 1 0 5)]
    (if wide
      (foreach
        ([i : i64 0 n])
        (if (or (and (< i 7) (> (array-ref short i) 2)) (= (array-ref xs i) 4))
          (set! (array-ref out i) 1)
          (set! (array-ref out i) 2)))
      (for [i (iterator.range 0 n)]
        (if (or (and (< i 7) (> (array-ref short i) 2)) (= (array-ref xs i) 4))
          (set! (array-ref out i) 1)
          (set! (array-ref out i) 2))))))

;; Lanes leave the loop on different trips.
(define (trips
  [wide : bool]
  [xs : (& xs (Slice i64))]
  [out : (&mut out (Slice i64))]
  [n : i64]
  [flag : bool]) : unit
  (if wide
    (foreach
      ([i : i64 0 n])
      (let
        [x : i64 (array-ref xs i)]
        (while (and
          (< (array-ref out i) 20)
          (or (> x 3) (and flag (not (> (array-ref out i) 5)))))
          (set! (array-ref out i) (+ (array-ref out i) x 2)))))
    (for [i (iterator.range 0 n)]
      (let
        [x : i64 (array-ref xs i)]
        (while (and
          (< (array-ref out i) 20)
          (or (> x 3) (and flag (not (> (array-ref out i) 5)))))
          (set! (array-ref out i) (+ (array-ref out i) x 2)))))))

(define (check
  [name : (& name str)]
  [run : (-> bool (& (Slice i64)) (&mut (Slice i64)) i64 bool unit)]) : unit
  (let
    [xs : (Array i64 40) (make-array i64 40)]
    (for [k (iterator.range 0 40)]
      (set! (array-ref xs k) (- (% (* k 5) 14) 1)))
    (for [n (iterator.range 0 41)]
      (for [turn (iterator.range 0 2)]
        (let
          [got : (Array i64 40) (make-array i64 40)]
          [want : (Array i64 40) (make-array i64 40)]
          (run true (& xs) (&mut got) n (= turn 1))
          (run false (& xs) (&mut want) n (= turn 1))
          (+= checks 1)
          (for [at (iterator.range 0 40)]
            (when
              (!= (array-ref got at) (array-ref want at))
              (+= failures 1)
              (io.println
                "{} length {} turn {} index {}: got {}, want {}"
                name
                n
                turn
                at
                (array-ref got at)
                (array-ref want at)))))))))

(define (main) : i64
  (check "and-2" and-2)
  (check "and-3" and-3)
  (check "or-2" or-2)
  (check "or-3" or-3)
  (check "not-and" not-and)
  (check "not-or" not-or)
  (check "and-of-or" and-of-or)
  (check "or-of-and" or-of-and)
  (check "if-in-if" if-in-if)
  (check "deep" deep)
  (check "uniform" uniform)
  (check "uniform-first" uniform-first)
  (check "uniform-last" uniform-last)
  (check "uniform-nested" uniform-nested)
  (check "guarded" guarded)
  (check "trips" trips)
  (io.println "{} checks, {} failures" checks failures)
  (if (= failures 0)
    0
    1))