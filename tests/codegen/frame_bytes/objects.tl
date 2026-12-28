;; Objects that are alive together keep their own frame bytes. Every object is
;; filled with a pattern of its own through a call, other objects are written,
;; and then all of them are read back. No address leaves a borrow, so the
;; optimizer may still remove, split or move an object.
(defstruct Pair
  (x i64)
  (y i64))

;; The recursive helpers stay calls.
(define (put! [w : (&mut (Slice i64))] [seed : i64] [k : i64]) : unit
  (when
    (< k (array-length w))
    (set! (array-ref w k) (+ seed (* k k)))
    (put! w seed (+ k 1))))

;; The number of elements that no longer hold what `put!` wrote.
(define (wrong [w : (& (Slice i64))] [seed : i64] [k : i64]) : i64
  (if (>= k (array-length w))
    0
    (+
      (if (= (array-ref w k) (+ seed (* k k)))
        0
        1)
      (wrong w seed (+ k 1)))))

(define (set-pair! [p : (&mut Pair)] [seed : i64] [n : i64]) : unit
  (if (<= n 0)
    (begin
      (set! p.x seed)
      (set! p.y (+ seed 9)))
    (set-pair! p seed (- n 1))))

(define (wrong-pair [p : (& Pair)] [seed : i64] [n : i64]) : i64
  (if (<= n 0)
    (if (and (= p.x seed) (= p.y (+ seed 9)))
      0
      1)
    (wrong-pair p seed (- n 1))))

(define (straight [s : i64]) : i64
  (let
    [a (make-array i64 3)]
    [p : Pair (Pair 0 0)]
    [b (make-array i64 7)]
    [q : Pair (Pair 0 0)]
    [c (make-array i64 1)]
    (put! (&mut a) s 0)
    (set-pair! (&mut p) (+ s 1000) 2)
    (put! (&mut b) (+ s 2000) 0)
    (set-pair! (&mut q) (+ s 3000) 2)
    (put! (&mut c) (+ s 4000) 0)
    (+
      (+ (wrong (& a) s 0) (wrong-pair (& p) (+ s 1000) 2))
      (+
        (wrong (& b) (+ s 2000) 0)
        (+ (wrong-pair (& q) (+ s 3000) 2) (wrong (& c) (+ s 4000) 0))))))

;; `outer` is written before the branch, changed in one arm and read after the
;; join. The objects of the two arms may share bytes with each other, never
;; with `outer`.
(define (branches [s : i64]) : i64
  (let
    [outer (make-array i64 5)]
    [seed : i64 s]
    [bad : i64 0]
    (put! (&mut outer) seed 0)
    (if (= (bit-and s 1) 0)
      (let
        [even (make-array i64 6)]
        [p : Pair (Pair 0 0)]
        (put! (&mut even) (+ s 1000) 0)
        (set-pair! (&mut p) (+ s 1500) 1)
        (+= bad (wrong (& outer) seed 0))
        (+= bad (wrong (& even) (+ s 1000) 0))
        (+= bad (wrong-pair (& p) (+ s 1500) 1)))
      (let
        [odd (make-array i64 9)]
        (put! (&mut odd) (+ s 2000) 0)
        (+= bad (wrong (& outer) seed 0))
        (set! seed (+ s 3000))
        (put! (&mut outer) seed 0)
        (+= bad (wrong (& odd) (+ s 2000) 0))))
    (let
      [late (make-array i64 4)]
      (put! (&mut late) (+ s 4000) 0)
      (+= bad (wrong (& late) (+ s 4000) 0)))
    (+ bad (wrong (& outer) seed 0))))

;; `keep` is only read inside the loop, so its last read in the text is not its
;; last read: the next trip reads it again, after `step` was written.
(define (loops [n : i64]) : i64
  (let
    [keep (make-array i64 5)]
    [carried (make-array i64 4)]
    [bad : i64 0]
    [i : i64 0]
    (put! (&mut keep) 100 0)
    (put! (&mut carried) 5000 0)
    (while (< i n)
      (+= bad (wrong (& keep) 100 0))
      (+= bad (wrong (& carried) (+ 5000 i) 0))
      (let
        [step (make-array i64 6)]
        [j : i64 0]
        (put! (&mut step) (+ 200 i) 0)
        (while (< j 3)
          (let
            [inner : Pair (Pair 0 0)]
            (set-pair! (&mut inner) (+ (* i 10) j) j)
            (+= bad (wrong (& step) (+ 200 i) 0))
            (+= bad (wrong-pair (& inner) (+ (* i 10) j) j)))
          (+= j 1)))
      (+= i 1)
      (put! (&mut carried) (+ 5000 i) 0))
    bad))

;; Two objects change places on every trip, by value.
(define (swapped [n : i64]) : i64
  (let
    [a : Pair (Pair 0 0)]
    [b : Pair (Pair 0 0)]
    [i : i64 0]
    [bad : i64 0]
    (set-pair! (&mut a) 10 1)
    (set-pair! (&mut b) 70 1)
    (while (< i n)
      (let
        [t : Pair a]
        (set! a b)
        (set! b t))
      (+= i 1)
      (+=
        bad
        (wrong-pair
          (& a)
          (if (= (bit-and i 1) 1)
            70
            10)
          1))
      (+=
        bad
        (wrong-pair
          (& b)
          (if (= (bit-and i 1) 1)
            10
            70)
          1)))
    bad))

;; Large objects between small ones: past one page and past a signed byte of
;; displacement.
(define (large [s : i64]) : i64
  (let
    [low (make-array i64 2)]
    [big (make-array i64 700)]
    [mid : Pair (Pair 0 0)]
    [huge (make-array i64 1300)]
    [high (make-array i64 2)]
    (put! (&mut low) s 0)
    (set-pair! (&mut mid) (+ s 1) 1)
    (put! (&mut high) (+ s 2) 0)
    (put! (&mut big) (+ s 3) 0)
    (put! (&mut huge) (+ s 4) 0)
    (+
      (+ (wrong (& low) s 0) (wrong-pair (& mid) (+ s 1) 1))
      (+
        (wrong (& high) (+ s 2) 0)
        (+ (wrong (& big) (+ s 3) 0) (wrong (& huge) (+ s 4) 0))))))

;; Each level holds its own objects while the levels below it run.
(define (nested [n : i64]) : i64
  (let
    [a (make-array i64 3)]
    [p : Pair (Pair 0 0)]
    (put! (&mut a) (* n 100) 0)
    (set-pair! (&mut p) (+ (* n 100) 50) 1)
    (let
      [below : i64
        (if (<= n 0)
          0
          (nested (- n 1)))]
      (+
        below
        (+ (wrong (& a) (* n 100) 0) (wrong-pair (& p) (+ (* n 100) 50) 1))))))

(define (main) : i64
  (unless (= (straight 7) 0) (return 1))
  (unless (= (+ (branches 8) (branches 9)) 0) (return 2))
  (unless (= (loops 5) 0) (return 3))
  (unless (= (swapped 5) 0) (return 4))
  (unless (= (large 11) 0) (return 5))
  (unless (= (nested 6) 0) (return 6))
  42)