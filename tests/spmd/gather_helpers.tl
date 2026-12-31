;; Helpers that read an array at a computed index, and index with an element that a
;; helper reads, next to stores that reach the same array by another path. One `--cfg`
;; names the body of the loop. The gangs have to leave what the `for` loop leaves.
(import stdlib.io)
(import stdlib.iterator)

(defstruct Owner
  (pad i64)
  (a (__tl_dyn-array i64)))

(define G : (Array i64 41)
  (make-array i64 41))

(define (pick [w : (& (Slice i64))] [j : i64]) : i64
  (array-ref w j))

(define (pick-fixed [w : (& (Array i64 41))] [j : i64]) : i64
  (array-ref w j))

(define (pick-owner [t : (& Owner)] [j : i64]) : i64
  (array-ref t.a j))

(define (pick-g [j : i64]) : i64
  (array-ref G j))

(define (put-g [i : i64] [v : i64]) : unit
  (set! (array-ref G i) v))

(define (put-owner [t : (&mut Owner)] [i : i64] [v : i64]) : unit
  (set! (array-ref (deref t).a i) v))

;; The table is only read.
(cfg
  read-param
  (defmacro (turn [i : Expr] [t : Expr] [o : Expr] [k : Expr] [w : Expr]) : Expr
    `(set! (array-ref ,o ,i) (pick ,w (array-ref ,k ,i)))))

(cfg
  read-owner
  (defmacro (turn [i : Expr] [t : Expr] [o : Expr] [k : Expr] [w : Expr]) : Expr
    `(set! (array-ref ,o ,i) (pick-owner ,t (array-ref ,k ,i)))))

(cfg
  read-global
  (defmacro (turn [i : Expr] [t : Expr] [o : Expr] [k : Expr] [w : Expr]) : Expr
    `(set!
      (array-ref ,o ,i)
      (+ (pick-g (array-ref ,k ,i)) (pick-fixed (& G) (array-ref ,k ,i))))))

;; The index is an element from before the store, and one from after it.
(cfg
  index-before
  (defmacro (turn [i : Expr] [t : Expr] [o : Expr] [k : Expr] [w : Expr]) : Expr
    `(let
      [j : i64 (pick-g ,i)]
      (begin
        (put-g ,i (array-ref ,k ,i))
        (set! (array-ref ,o ,i) (pick ,w j))))))

(cfg
  index-after
  (defmacro (turn [i : Expr] [t : Expr] [o : Expr] [k : Expr] [w : Expr]) : Expr
    `(begin
      (put-g ,i (array-ref ,k ,i))
      (set! (array-ref ,o ,i) (pick ,w (pick-g ,i))))))

;; The table is stored to, so a gang would read what later iterations store.
(cfg
  store-global
  (defmacro (turn [i : Expr] [t : Expr] [o : Expr] [k : Expr] [w : Expr]) : Expr
    `(begin
      (put-g ,i (+ (array-ref ,k ,i) 1))
      (set! (array-ref ,o ,i) (pick-g (array-ref ,k ,i))))))

(cfg
  store-fixed
  (defmacro (turn [i : Expr] [t : Expr] [o : Expr] [k : Expr] [w : Expr]) : Expr
    `(begin
      (set! (array-ref ,o ,i) (pick-fixed (& G) (array-ref ,k ,i)))
      (put-g ,i (array-ref ,k ,i)))))

(cfg
  store-owner
  (defmacro (turn [i : Expr] [t : Expr] [o : Expr] [k : Expr] [w : Expr]) : Expr
    `(begin
      (put-owner ,t ,i (+ (array-ref ,k ,i) 1))
      (set! (array-ref ,o ,i) (pick-owner ,t (array-ref ,k ,i))))))

;; One element that a turn of the loop stores is part of every index.
(cfg
  store-one
  (defmacro (turn [i : Expr] [t : Expr] [o : Expr] [k : Expr] [w : Expr]) : Expr
    `(begin
      (put-g ,i (array-ref ,k ,i))
      (set!
        (array-ref ,o ,i)
        (pick ,w (bit-and (+ (array-ref ,k ,i) (pick-g 3)) 31))))))

(define (gangs
  [t : (&mut Owner)]
  [o : (&mut (Slice i64))]
  [k : (& (Slice i64))]
  [w : (& (Slice i64))])
  (:cold) : unit
  (foreach ([i : i64 0 41]) (turn i t o k w)))

(define (turns
  [t : (&mut Owner)]
  [o : (&mut (Slice i64))]
  [k : (& (Slice i64))]
  [w : (& (Slice i64))])
  (:cold) : unit
  (for [i (iterator.range 0 41)]
    (turn i t o k w)))

(define (hash [gang : bool]) : i64
  (let
    [a : (__tl_dyn-array i64) (__tl_make-array i64 41)]
    [o : (Array i64 41) (make-array i64 41)]
    [k : (Array i64 41) (make-array i64 41)]
    [w : (Array i64 41) (make-array i64 41)]
    [sum : i64 0]
    (for [i (iterator.range 0 41)]
      (set! (array-ref G i) (% (+ (* i 13) 5) 41))
      (set! (array-ref a i) (% (* i 7) 41))
      (set! (array-ref k i) (% (* i 3) 41))
      (set! (array-ref w i) (% (* i 11) 41)))
    (cfg trap (set! (array-ref k 22) 41) unit)
    (cfg trap-negative (set! (array-ref k 22) -3) unit)
    (let
      [t : Owner (Owner 0 a)]
      (if gang
        (gangs (&mut t) (&mut o) (& k) (& w))
        (turns (&mut t) (&mut o) (& k) (& w)))
      (for [i (iterator.range 0 41)]
        (set!
          sum
          (bit-and
            (+
              (* sum 31)
              (+
                (array-ref o i)
                (+ (* 3 (array-ref t.a i)) (* 5 (array-ref G i)))))
            4294967295))))
    sum))

(define (main) : i64
  (if (= (hash true) (hash false))
    0
    1))