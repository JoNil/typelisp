;; An address of `g.a` that is not read at once may be written through.
(defstruct Inner
  (x i64)
  (y i64))

(defstruct State
  (a i64)
  (inner Inner)
  (items (Array i64 2)))

(define g : State
  (State 1 (Inner 2 3) (array 4 5)))

(define (callee) : i64
  (unsafe
    (let
      [p (ptr-addr-of g.a)]
      (ptr-write! p 9)
      (ptr-read p))))

(define (use [r : (&mut State)]) : i64
  (let
    [n : i64 (callee)]
    (+= r.a n)
    (+ n r.a)))

(define (main) : i64
  (use (&mut g)))