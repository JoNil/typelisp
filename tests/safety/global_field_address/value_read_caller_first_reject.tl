;; `g.a` passed to a call inside the address of another place is a read of `g`.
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

(define other : State
  (State 1 (Inner 2 3) (array 4 5)))

(define (pick [i : i64]) : i64
  (- i 1))

(define (callee) : i64
  (unsafe
    (ptr-read (ptr-addr-of (array-ref other.items (pick g.a))))))