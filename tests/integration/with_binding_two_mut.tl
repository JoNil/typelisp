;; #12541: a `with` binding of a Copy value is a copy, so two live `&mut` of the
;; name never reach the same place, even from a re-entered closure.
(defstruct S
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (drop-s [_s : S]) : unit
  unit)

(define (nop [n : i64]) : i64
  n)

(define self : (-> i64 i64)
  nop)

(define (outer [p : (&mut S)]) : i64
  (begin
    (set! p.a 3)
    (self 1)
    p.a))

(define (inner [p : (&mut S)]) : i64
  (begin
    (set! p.a 77)
    0))

(define (main) : i64
  (let
    [s (S 1 2 3 4)]
    (set!
      self
      (lambda ([n : i64]) : i64
        (with
          ([o s drop-s])
          (if (= n 1)
            (inner (&mut o))
            (outer (&mut o))))))
    (self 0)))