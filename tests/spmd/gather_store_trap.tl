;; A gang stores an element that also indexes a table, and only then finds an index past
;; the end of another array. The scalar loop that takes over has to find the old elements:
;; the trap is at the array of 20 elements and not at the table of 2. One `--cfg` names
;; the index that fails.
(import stdlib.iterator)

(cfg
  back
  (defmacro (last-index [i : Expr] [x : Expr] [k : Expr]) : Expr
    `(- 37 ,i)))

(cfg
  twice
  (defmacro (last-index [i : Expr] [x : Expr] [k : Expr]) : Expr
    `(+ (+ ,i ,i) 14)))

(cfg
  chosen
  (defmacro (last-index [i : Expr] [x : Expr] [k : Expr]) : Expr
    `(if (> ,x 5)
      3
      25)))

(cfg
  sum
  (defmacro (last-index [i : Expr] [x : Expr] [k : Expr]) : Expr
    `(+ (array-ref ,k ,i) (+ ,i 14))))

(cfg
  assigned
  (defmacro (last-index [i : Expr] [x : Expr] [k : Expr]) : Expr
    `(let
      [j : i64 ,i]
      (begin
        (when (= (array-ref ,k 0) 0) (set! j (- 37 ,i)))
        j))))

(cfg
  loaded
  (defmacro (last-index [i : Expr] [x : Expr] [k : Expr]) : Expr
    `(+ (array-ref ,k (- 39 ,i)) 13)))

(cfg
  masked
  (defmacro (bump [a : Expr] [i : Expr] [x : Expr]) : Expr
    `(when (!= ,i 2) (set! (array-ref ,a ,i) (+ (array-ref ,a ,i) 1)))))

(cfg
  (not masked)
  (defmacro (bump [a : Expr] [i : Expr] [x : Expr]) : Expr
    `(set! (array-ref ,a ,i) (+ (array-ref ,a ,i) 1))))

(define (run
  [t : (& (Slice i64))]
  [k : (& (Slice i64))]
  [a : (&mut (Slice i64))]
  [b : (& (Slice i64))]
  [o : (&mut (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [x : i64 (array-ref t (array-ref a i))]
      (begin
        (bump a i x)
        (set! (array-ref o i) (+ x (array-ref b (last-index i x k))))))))

(define (main) : i64
  (let
    [t : (Array i64 2) (make-array i64 2)]
    [k : (Array i64 40) (make-array i64 40)]
    [a : (Array i64 40) (make-array i64 40)]
    [b : (Array i64 20) (make-array i64 20)]
    [o : (Array i64 40) (make-array i64 40)]
    (for [i (iterator.range 0 40)]
      (set! (array-ref a i) 1)
      (set! (array-ref k i) (* 2 (% (* i 7) 40))))
    (run (& t) (& k) (&mut a) (& b) (&mut o) 40)
    0))