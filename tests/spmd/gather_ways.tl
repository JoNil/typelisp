;; Gathers that run only if a condition holds which is one value for the whole loop. A
;; gang takes the way that has them, and the scalar loop runs if the condition goes the
;; other way. Every function runs with F and H as the bits of a number from 0 to 3, and
;; prints one hash of all that it stored.
(import stdlib.io)
(import stdlib.iterator)

;; Both conditions have to hold, and nothing is stored if one does not.
(define (nested
  [f : bool]
  [h : bool]
  [t : (& t (Slice i64))]
  [k : (& k (Slice i64))]
  [o : (&mut o (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (when f (when h (set! (array-ref o i) (array-ref t (array-ref k i)))))))

;; The gang has stored before it finds out that it has to leave.
(define (stored
  [f : bool]
  [h : bool]
  [t : (& t (Slice i64))]
  [k : (& k (Slice i64))]
  [o : (&mut o (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (begin
      (set! (array-ref o i) (+ (array-ref o i) 7))
      (when
        (or f h)
        (set! (array-ref o i) (+ (array-ref o i) (array-ref t (array-ref k i))))))))

;; A variable that changes on both sides, and again further in.
(define (assigned
  [f : bool]
  [h : bool]
  [t : (& t (Slice i64))]
  [k : (& k (Slice i64))]
  [o : (&mut o (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [v : i64 i]
      (if f
        (begin
          (+= v 100)
          (when h (set! v (+ v (array-ref t (array-ref k i))))))
        (set! v (- 0 v)))
      (set! (array-ref o i) (* v 3)))))

;; The second way has the gather, and a value of the first way is not used.
(define (second
  [f : bool]
  [h : bool]
  [t : (& t (Slice i64))]
  [k : (& k (Slice i64))]
  [o : (&mut o (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref o i)
      (+
        (if f
          (- 5 i)
          (array-ref t (array-ref k i)))
        (if h
          1000
          2000)))))

;; Two ways lead to the gather, and one of them only behind a load.
(define (late
  [f : bool]
  [h : bool]
  [t : (& t (Slice i64))]
  [k : (& k (Slice i64))]
  [o : (&mut o (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (when
      (or f (and h (> (array-ref t 3) 14)))
      (set! (array-ref o i) (array-ref t (array-ref k i))))))

(defmacro (hash-of
  [name : Expr]
  [run : Expr]
  [table : Expr]
  [keys : Expr]
  [out : Expr]) : Expr
  `(let
    [hash : i64 0]
    (for [bits (iterator.range 0 4)]
      (for [i (iterator.range 0 77)]
        (set! (array-ref ,out i) i))
      (,run
        (= (bit-and bits 1) 1)
        (>= bits 2)
        (& ,table)
        (& ,keys)
        (&mut ,out)
        (- 77 bits))
      (for [i (iterator.range 0 77)]
        (set! hash (bit-and (+ (* hash 31) (array-ref ,out i)) 4294967295))))
    (io.println "{} {}" ,name hash)))

(define (main) : i64
  (let
    [table : (Array i64 77) (make-array i64 77)]
    [keys : (Array i64 77) (make-array i64 77)]
    [out : (Array i64 77) (make-array i64 77)]
    (for [i (iterator.range 0 77)]
      (set! (array-ref table i) (* i 5))
      (set! (array-ref keys i) (% (* i 31) 77)))
    (hash-of "nested" nested table keys out)
    (hash-of "stored" stored table keys out)
    (hash-of "assigned" assigned table keys out)
    (hash-of "second" second table keys out)
    (hash-of "late" late table keys out)
    0))