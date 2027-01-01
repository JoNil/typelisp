;; Several tables read at the same computed index. Every lane's index stays in use
;; past the test of the next table's bounds, which leaves that test no free register.
(import stdlib.iterator)

(define (gangs
  [o : (&mut (Slice i32))]
  [k : (& (Slice i32))]
  [a : (& (Slice i32))]
  [b : (& (Slice i32))]
  [c : (& (Slice i32))])
  (:cold) : unit
  (foreach
    ([i : i64 0 41])
    (let
      [j : i64 (cast (array-ref k i) : i64)]
      (set!
        (array-ref o i)
        (+ (array-ref a j) (+ (array-ref b j) (array-ref c j)))))))

(define (main) : i64
  (let
    [o (make-array i32 41)]
    [k (make-array i32 41)]
    [a (make-array i32 41)]
    [b (make-array i32 41)]
    [c (make-array i32 41)]
    [bad : i64 0]
    (for [i (iterator.range 0 41)]
      (set! (array-ref k i) (cast (% (* i 3) 41) : i32))
      (set! (array-ref a i) (cast (* i 7) : i32))
      (set! (array-ref b i) (cast (+ (* i 11) 1000) : i32))
      (set! (array-ref c i) (cast (- 5 (* i 13)) : i32)))
    (cfg trap (set! (array-ref k 22) (cast 41 : i32)) unit)
    (gangs (&mut o) (& k) (& a) (& b) (& c))
    (for [i (iterator.range 0 41)]
      (when
        (!= (cast (array-ref o i) : i64) (+ 1005 (* 5 (% (* i 3) 41))))
        (+= bad 1)))
    bad))