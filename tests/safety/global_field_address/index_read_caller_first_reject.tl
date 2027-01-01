;; The index `g.a` of an addressed element is a read of `g`.
(defstruct Inner
  (x i64)
  (y i64))

(defstruct State
  (a i64)
  (inner Inner)
  (items (Array i64 2)))

(define g : State
  (State 1 (Inner 2 3) (array 4 5)))

(define (use [r : (&mut State)]) : i64
  (let
    [n : i64 (callee)]
    (+= r.a n)
    (+ n r.a)))

(define (main) : i64
  (use (&mut g)))

(define other : (Array i64 2)
  (array 6 7))

(define (callee) : i64
  (unsafe
    (ptr-read (ptr-addr-of (array-ref other g.a)))))