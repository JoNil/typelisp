;; One index reads two arrays, the second one shorter, and is replaced between them. The
;; gang checks each lane right before its load. One `--cfg` puts an index past the end of
;; one array or of both, and the trap has to be the first one of the `for` loop.
;; `fields` reads arrays in a struct, whose addresses are loaded between check and load.
(import stdlib.iterator)

(defstruct Tables
  (a (__tl_dyn-array i32))
  (b (__tl_dyn-array i32)))

(defmacro (turn
  [i : Expr]
  [o : Expr]
  [p : Expr]
  [k : Expr]
  [a : Expr]
  [b : Expr]) : Expr
  `(let
    [j : i64 (array-ref ,k ,i)]
    (begin
      (set! (array-ref ,o ,i) (array-ref ,a j))
      (set! (array-ref ,k ,i) 0)
      (set!
        (array-ref ,p ,i)
        (+ (array-ref ,b j) (array-ref ,a (array-ref ,k ,i)))))))

(define (gangs
  [o : (&mut (Slice i32))]
  [p : (&mut (Slice i32))]
  [k : (&mut (Slice i64))]
  [a : (& (Slice i32))]
  [b : (& (Slice i32))])
  (:cold) : unit
  (foreach ([i : i64 0 41]) (turn i o p k a b)))

(define (field-gangs
  [o : (&mut (Slice i32))]
  [p : (&mut (Slice i32))]
  [k : (&mut (Slice i64))]
  [t : (& Tables)])
  (:cold) : unit
  (foreach ([i : i64 0 41]) (turn i o p k t.a t.b)))

(define (turns
  [o : (&mut (Slice i32))]
  [p : (&mut (Slice i32))]
  [k : (&mut (Slice i64))]
  [a : (& (Slice i32))]
  [b : (& (Slice i32))])
  (:cold) : unit
  (for [i (iterator.range 0 41)]
    (turn i o p k a b)))

(define (hash [gang : bool]) : i64
  (let
    [o : (Array i32 41) (make-array i32 41)]
    [p : (Array i32 41) (make-array i32 41)]
    [k : (Array i64 41) (make-array i64 41)]
    [a : (Array i32 41) (make-array i32 41)]
    [b : (Array i32 23) (make-array i32 23)]
    [ta : (__tl_dyn-array i32) (__tl_make-array i32 41)]
    [tb : (__tl_dyn-array i32) (__tl_make-array i32 23)]
    [sum : i64 0]
    (for [i (iterator.range 0 41)]
      (set! (array-ref k i) (% (* i 7) 23))
      (set! (array-ref a i) (cast (+ (* i 3) 5) : i32))
      (set! (array-ref ta i) (array-ref a i)))
    (for [i (iterator.range 0 23)]
      (set! (array-ref b i) (cast (* i 11) : i32))
      (set! (array-ref tb i) (array-ref b i)))
    ;; Lane 5 of a gang of 8, and lane 1 of one of 4.
    (cfg trap-short (set! (array-ref k 13) 30) unit)
    (cfg trap-long (set! (array-ref k 13) 41) unit)
    (cfg trap-negative (set! (array-ref k 13) -3) unit)
    ;; A later lane fails in the first array, and an earlier one in the second.
    (cfg
      trap-order
      (begin
        (set! (array-ref k 10) 30)
        (set! (array-ref k 13) 41))
      unit)
    (if gang
      (cfg
        fields
        (let
          [t : Tables (Tables ta tb)]
          (field-gangs (&mut o) (&mut p) (&mut k) (& t)))
        (gangs (&mut o) (&mut p) (&mut k) (& a) (& b)))
      (turns (&mut o) (&mut p) (&mut k) (& a) (& b)))
    (for [i (iterator.range 0 41)]
      (set!
        sum
        (bit-and
          (+
            (* sum 31)
            (+
              (* (cast (array-ref o i) : i64) 7)
              (+ (cast (array-ref p i) : i64) (array-ref k i))))
          1073741823)))
    sum))

(define (main) : i64
  (if (= (hash true) (hash false))
    0
    1))