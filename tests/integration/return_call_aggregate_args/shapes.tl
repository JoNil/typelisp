;; #11759: by-value arguments of a direct call in return position, or under
;; `box`, whose result comes back in a hidden slot. Each printed number has one
;; digit group per value that must arrive, in order.
(import stdlib.io)
(import callees)

(defstruct Words
  (a i64)
  (b i64)
  (c i64))

(defstruct Point
  (x i32)
  (y i32))

(defstruct Two
  (a i64)
  (b i64))

(defstruct Five
  (a i64)
  (b i64)
  (c i64)
  (d i64)
  (e i64))

(defstruct OneFloat
  (f f64))

(defenum Outcome
  (Good i64 i64 i64)
  (Bad String i64))

(define (show [w : Words]) : unit
  (io.print "{} {} {}\n" w.a w.b w.c))

(define (show-outcome [o : Outcome]) : unit
  (match o
    [(Good a b c) (io.print "good {} {} {}\n" a b c)]
    [(Bad s n) (io.print "bad {} {}\n" s n)]))

;; Positions.
(define (three-arrays
  [a : (Array i32 2)]
  [k : i64]
  [b : (Array i64 2)]
  [f : f64]
  [c : (Array i8 3)])
  (:cold) : Words
  (Words
    (+ (* 10 (cast (array-ref a 0) : i64)) (cast (array-ref a 1) : i64))
    (+ (* 100 k) (+ (* 10 (array-ref b 0)) (array-ref b 1)))
    (+
      (* 100 (cast f : i64))
      (+ (* 10 (cast (array-ref c 0) : i64)) (cast (array-ref c 2) : i64)))))

(define (return-three-arrays [k : i64])
  (:cold) : Words
  (three-arrays
    (array (cast k : i32) 2)
    3
    (array 4 5)
    6.0
    (array (cast 7 : i8) 8 9)))

;; Element types and sizes, from one register to the stack.
(define (f64-two [v : (Array f64 2)] [k : i64])
  (:cold) : Words
  (Words (cast (array-ref v 0) : i64) (cast (array-ref v 1) : i64) k))

(define (return-f64-two [k : i64])
  (:cold) : Words
  (f64-two (array 1.0 2.0) k))

(define (f32-one [k : i64] [v : (Array f32 1)])
  (:cold) : Words
  ;; lint-allow: single-element-array-cell -- the one-register array under test
  (Words k (cast (array-ref v 0) : i64) 3))

(define (return-f32-one [k : i64])
  (:cold) : Words
  (f32-one k (array (cast 2.0 : f32))))

(define (points [k : i64] [v : (Array Point 2)])
  (:cold) : Words
  (let
    [p : Point (array-ref v 0)]
    [q : Point (array-ref v 1)]
    (Words
      k
      (+ (* 10 (cast p.x : i64)) (cast p.y : i64))
      (+ (* 10 (cast q.x : i64)) (cast q.y : i64)))))

(define (return-points [k : i64])
  (:cold) : Words
  (points k (array (Point 2 3) (Point 4 5))))

(define (words-five [k : i64] [v : (Array i64 5)])
  (:cold) : Words
  (Words
    (+ (* 10 k) (array-ref v 0))
    (+ (* 10 (array-ref v 1)) (array-ref v 2))
    (+ (* 10 (array-ref v 3)) (array-ref v 4))))

(define (return-words-five [k : i64])
  (:cold) : Words
  (words-five k (array 2 3 4 5 6)))

;; Tuples.
(define (tuples [t : (Tuple i64 f64)] [k : i64] [u : (Tuple i32 i32)])
  (:cold) : Words
  (Words
    (+ (* 10 (tuple-ref t 0)) (cast (tuple-ref t 1) : i64))
    k
    (+ (* 10 (cast (tuple-ref u 0) : i64)) (cast (tuple-ref u 1) : i64))))

(define (return-tuples [k : i64])
  (:cold) : Words
  (tuples (tuple k 2.0) 3 (tuple (cast 4 : i32) (cast 5 : i32))))

;; Structs, a String and an Array in one call.
(define (mixed
  [a : Two]
  [b : Words]
  [v : (Array i64 1)]
  [c : Five]
  [s : String]
  [o : OneFloat])
  (:cold) : Outcome
  ;; lint-allow: single-element-array-cell -- the one-register array under test
  (if (= (array-ref v 0) 6)
    (Good
      (+ (* 10 a.a) a.b)
      (+ (* 100 b.a) (+ (* 10 b.b) b.c))
      (+ (* 100 c.a) (+ (* 10 c.e) (cast o.f : i64))))
    (Bad s (array-ref v 0))))

(define (return-mixed [k : i64])
  (:cold) : Outcome
  (mixed
    (Two 1 2)
    (Words 3 4 5)
    (array k)
    (Five 7 0 0 0 8)
    "text"
    (OneFloat 9.0)))

;; Recursion in return position.
(define (self [n : i64] [v : (Array i64 1)]) : Words
  ;; lint-allow: single-element-array-cell -- the one-register array under test
  (if (= n 0)
    (Words (array-ref v 0) 1 2)
    (self (- n 1) (array (+ n (* 10 (array-ref v 0)))))))

(define (even-step [n : i64] [v : (Array i32 2)]) : Words
  (if (= n 0)
    (Words (cast (array-ref v 0) : i64) (cast (array-ref v 1) : i64) 0)
    (odd-step (- n 1) (array (array-ref v 1) (+ (array-ref v 0) 1)))))

(define (odd-step [n : i64] [v : (Array i32 2)]) : Words
  (if (= n 0)
    (Words (cast (array-ref v 0) : i64) (cast (array-ref v 1) : i64) 1)
    (even-step (- n 1) (array (array-ref v 1) (+ (array-ref v 0) 2)))))

;; Under every form that keeps the return position.
(define (one [k : i64] [v : (Array i64 1)])
  (:cold) : Words
  ;; lint-allow: single-element-array-cell -- the one-register array under test
  (Words k (array-ref v 0) 3))

(define (nested [k : i64])
  (:cold) : Words
  (cond
    [(= k 0) (one k (array 10))]
    [(= k 1)
      (if (> k 0)
        (one k (array 11))
        (Words 0 0 0))]
    [(= k 2)
      (let
        [v : (Array i64 1) (array (+ k 10))]
        (one k v))]
    [else
      (match k
        [3 (one k (array 13))]
        [_ (return (one k (array 14)))])]))

;; A parameter passed on, and the callee's writes to its own copy.
(define (forward [k : i64] [v : (Array i64 1)])
  (:cold) : Words
  (one k v))

(define (clobber [v : (Array i64 2)] [w : (Array i64 1)])
  (:cold) : Words
  ;; lint-allow: single-element-array-cell -- the one-register array under test
  (let
    [a : i64 (array-ref v 0)]
    [b : i64 (array-ref w 0)]
    (set! (array-ref v 0) 77)
    (set! (array-ref w 0) 78)
    (Words a b (+ (array-ref v 0) (array-ref w 0)))))

(define (box-clobber [k : i64])
  (:cold) : Words
  (let
    [v : (Array i64 2) (array k 2)]
    [w : (Array i64 1) (array 3)]
    [boxed : (Box Words) (box (clobber v w))]
    (match (deref boxed)
      [(Words a b _) (Words (+ (* 10 a) b) (array-ref v 0) (array-ref w 0))])))

;; Another module's functions.
(define (return-imported [k : i64])
  (:cold) : callees.Words
  (if (> k 0)
    (callees.two k (array 10 20))
    (callees.bytes (array (cast 1 : i8) 2 3 4) k)))

(define (show-imported [w : callees.Words]) : unit
  (io.print "{} {} {}\n" w.a w.b w.c))

(define (main) : i64
  (show (return-three-arrays 1))
  (show (return-f64-two 3))
  (show (return-f32-one 1))
  (show (return-points 1))
  (show (return-words-five 1))
  (show (return-tuples 1))
  (show-outcome (return-mixed 6))
  (show-outcome (return-mixed 5))
  (show (self 3 (array 4)))
  (show (even-step 3 (array (cast 1 : i32) 2)))
  (show (nested 0))
  (show (nested 1))
  (show (nested 2))
  (show (nested 3))
  (show (nested 4))
  (show (forward 5 (array 15)))
  (show (box-clobber 1))
  (show-imported (return-imported 1))
  (show-imported (return-imported 0))
  0)