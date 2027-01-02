;; By-value aggregates in closure calls (#11737): every position, size and
;; result kind must reach the callee as the caller passed it, whichever way the
;; function value travels.
(import stdlib.io)
(import apply)
(import stdlib.string)

(defstruct Pair
  (a i64)
  (b i64))

(defstruct Big
  (a i64)
  (b i64)
  (c i64))

(defstruct Huge
  (a i64)
  (b i64)
  (c i64)
  (d i64)
  (e i64))

(defstruct Nested
  (tag String)
  (big Big)
  (items (Array i64 3)))

(defstruct Single
  (x f64))

(defstruct Holder
  (n i64)
  (f (-> Big (Array i64 3) i64 i64)))

;; Array first, middle and last.
(define (first [v : (Array i64 5)] [b : Big] [k : i64])
  (:cold) : i64
  (+ (* 100 b.a) (+ (* 10 b.c) (+ k (array-ref v 1)))))

(define (call-first [f : (-> (Array i64 5) Big i64 i64)] [b : Big])
  (:cold) : i64
  (f (array 1 2 3 4 5) b 1))

(define (middle [b : Big] [v : (Array i64 3)] [k : i64])
  (:cold) : i64
  (+ (* 1000 b.b) (+ (* 100 (array-ref v 2)) (+ (* 10 b.c) k))))

(define (call-middle [f : (-> Big (Array i64 3) i64 i64)] [b : Big])
  (:cold) : i64
  (+ 1 (f b (array 4 5 6) 7)))

(define (last [k : i64] [h : Huge] [v : (Array i64 5)])
  (:cold) : i64
  (+ (* 1000 h.a) (+ (* 100 h.e) (+ (* 10 (array-ref v 4)) k))))

(define (call-last [f : (-> i64 Huge (Array i64 5) i64)])
  (:cold) : i64
  (+ 1 (f 3 (Huge 1 2 3 4 5) (array 1 2 3 4 6))))

;; Tuples in registers and in memory, with floats.
(define (tuples
  [t : (Tuple i64 i64 i64)]
  [u : (Tuple i64 f64)]
  [p : Pair]
  [x : f64])
  (:cold) : i64
  (+
    (* 10000 (tuple-ref t 2))
    (+
      (* 1000 (cast (tuple-ref u 1) : i64))
      (+ (* 100 p.b) (+ (* 10 (cast x : i64)) (tuple-ref u 0))))))

(define (call-tuples
  [f : (-> (Tuple i64 i64 i64) (Tuple i64 f64) Pair f64 i64)])
  (:cold) : i64
  (+ 1 (f (tuple 1 2 3) (tuple 4 5.0) (Pair 6 7) 8.0)))

;; Structs of 16, 24 and 40 bytes together, and a struct result.
(define (sizes [p : Pair] [v : (Array i64 2)] [b : Big] [h : Huge])
  (:cold) : Big
  (Big (+ p.b (* 10 (array-ref v 1))) (+ b.c (* 10 h.e)) (+ h.a (* 10 p.a))))

(define (call-sizes [f : (-> Pair (Array i64 2) Big Huge Big)])
  (:cold) : i64
  (let
    [r : Big (f (Pair 1 2) (array 3 4) (Big 5 6 7) (Huge 8 1 1 1 9))]
    (+ r.a (+ (* 100 r.b) (* 10000 r.c)))))

;; Array and tuple results.
(define (returns [s : String] [v : (Array i64 5)])
  (:cold) : (Array i64 4)
  (array (string-length s) (array-ref v 4) 3 4))

(define (call-returns
  [f : (-> String (Array i64 5) (Array i64 4))]
  [s : String])
  (:cold) : i64
  (let
    [r : (Array i64 4) (f s (array 9 9 9 9 2))]
    (+ (array-ref r 0) (+ (* 10 (array-ref r 1)) (* 100 (array-ref r 3))))))

;; Nested aggregates and strings.
(define (nested [n : Nested] [t : (Tuple String i64 f64)] [s : String])
  (:cold) : i64
  (+
    (* 10000 (string-length n.tag))
    (+
      (* 1000 n.big.c)
      (+
        (* 100 (array-ref n.items 2))
        (+ (* 10 (tuple-ref t 1)) (string-length s))))))

(define (call-nested [f : (-> Nested (Tuple String i64 f64) String i64)])
  (:cold) : i64
  (+ 1 (f (Nested "abc" (Big 1 1 4) (array 1 1 5)) (tuple "x" 6 1.0) "wxyz")))

;; A one-float struct travels in a float register, without any Array beside it.
(define (single [s : Single] [k : i64])
  (:cold) : i64
  (+ k (* 10 (cast s.x : i64))))

(define (call-single [f : (-> Single i64 i64)] [s : Single])
  (:cold) : i64
  (+ 1 (f s 2)))

(define (tail-single [f : (-> Single i64 i64)] [s : Single])
  (:cold) : i64
  (f s 3))

(define (capture [base : Big])
  (:cold) : (-> (Array i64 5) Big i64 i64)
  (lambda ([v : (Array i64 5)] [b : Big] [k : i64]) : i64
    (+ (* 1000 base.b) (+ (* 100 b.c) (+ (* 10 (array-ref v 4)) k)))))

(define (call-field [h : Holder] [b : Big])
  (:cold) : i64
  (+ h.n (h.f b (array 1 2 3) 4)))

(define stored : (-> Big (Array i64 3) i64 i64)
  middle)

(define (wide [w : apply.Wide] [v : (Array i64 5)] [x : f64])
  (:cold) : i64
  (+
    (* 1000 w.e)
    (+ (* 100 (cast w.b : i64)) (+ (* 10 (array-ref v 3)) (cast x : i64)))))

(define (main) : i64
  (io.print "{}\n" (call-first first (Big 7 8 9)))
  (io.print "{}\n" (call-middle middle (Big 1 2 3)))
  (io.print "{}\n" (call-last last))
  (io.print "{}\n" (call-tuples tuples))
  (io.print "{}\n" (call-sizes sizes))
  (io.print "{}\n" (call-returns returns "hello"))
  (io.print "{}\n" (call-nested nested))
  (io.print "{}\n" (call-single single (Single 4.0)))
  (io.print "{}\n" (tail-single single (Single 5.0)))
  (io.print "{}\n" (call-first (capture (Big 1 2 3)) (Big 4 5 6)))
  (io.print "{}\n" (call-field (Holder 1 middle) (Big 1 2 3)))
  (io.print "{}\n" (stored (Big 1 2 3) (array 1 2 5) 4))
  (io.print "{}\n" (apply.relay wide 3))
  0)