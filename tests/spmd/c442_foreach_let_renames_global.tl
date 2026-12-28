;; C442: locals of a `foreach` body and of its bounds that start as a loaded global or
;; as another local. Each keeps its value. The function counterparts are in
;; tests/addr-taken-matrix/c442-let-renames-global.tl. Exits 42.
(import stdlib.iterator)

(define g : i64
  5)

(define (id [x : i64])
  (:cold) : i64
  x)

(define (set-g! [v : i64])
  (:cold) : unit
  (set! g v))

(define (fill-body [o : (&mut (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [x g]
      [y x]
      [j i]
      [k j]
      (set! (array-ref o i) (+ (* x 1000) (* y 100) (* j 10) k)))))

(define (fill-bounds [o : (&mut (Slice i64))] [n : i64])
  (:cold) : unit
  (let
    [lo g]
    [at lo]
    [hi n]
    [end hi]
    (foreach
      ([i : i64 at end])
      (let
        [x at]
        [y x]
        (set! (array-ref o i) (+ (* lo 100) (* x 10) y))))))

(define (sum [o : (& (Slice i64))])
  (:cold) : i64
  (let
    [s : i64 0]
    (for [i (iterator.range 0 40)]
      (+= s (array-ref o i)))
    s))

(define (foreach-body [n : i64])
  (:cold) : i64
  (let
    [o (make-array i64 40)]
    (fill-body (&mut o) (+ n 24))
    (sum (& o))))

(define (foreach-bounds [n : i64])
  (:cold) : i64
  (let
    [o (make-array i64 40)]
    (fill-bounds (&mut o) (+ n 24))
    (sum (& o))))

(define (main) : i64
  (let
    [n : i64 (id 9)]
    [body : i64 (foreach-body n)]
    [bounds : i64 (foreach-bounds n)]
    (set-g! 1)
    (cond
      [(!= body 187308) 1]
      [(!= bounds 15540) 2]
      [(!= (foreach-body n) (- 187308 (* 4400 33))) 3]
      [else 42])))