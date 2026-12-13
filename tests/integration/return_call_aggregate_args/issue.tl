;; #11759: a call in return position hands its caller's result slot to the
;; callee. Its Array arguments went as pointers instead of their bytes, so `two`
;; on Linux and `one` on both hosts read an address. `box` shares that path with
;; a slot on the heap.
(import stdlib.io)

(defstruct Words
  (a i64)
  (b i64)
  (c i64))

(define (two [k : i64] [v : (Array i64 2)])
  (:cold) : Words
  (Words (+ k (array-ref v 0)) (array-ref v 1) 3))

(define (one [k : i64] [v : (Array i64 1)])
  (:cold) : Words
  ;; lint-allow: single-element-array-cell -- the one-register array under test
  (Words k (array-ref v 0) 3))

(define (return-two [k : i64])
  (:cold) : Words
  (two k (array 10 20)))

(define (return-one [k : i64])
  (:cold) : Words
  (one k (array 30)))

(define (box-one [k : i64])
  (:cold) : (Box Words)
  (box (one k (array 40))))

(define (main) : i64
  (let
    [x : Words (return-two 1)]
    [y : Words (return-one 2)]
    [z : (Box Words) (box-one 4)]
    (io.print "{} {} {}\n" x.a x.b x.c)
    (io.print "{} {} {}\n" y.a y.b y.c)
    (match (deref z)
      [(Words a b c) (io.print "{} {} {}\n" a b c)])
    0))