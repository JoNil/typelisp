;; #12474: a nested call through `self` would hold a second `&mut` of the same `s`.
(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (idle [n : i64]) : i64
  n)

(define self : (-> i64 i64)
  idle)

(define (outer [p : (&mut Wide)]) : i64
  (begin
    (set! p.a 3)
    (self 1)
    p.a))

(define (inner [p : (&mut Wide)]) : i64
  (begin
    (set! p.a 77)
    0))

(define (main) : i64
  (let
    [s (Wide 1 2 3 4)]
    (set!
      self
      (lambda ([n : i64]) : i64
        (if (= n 1)
          (inner (&mut s))
          (outer (&mut s)))))
    (self 0)))