;; #12541: writing a `with` binding leaves its borrowed source as it was.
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

(define (hold [r : (& S)]) : i64
  (let
    [x r.a]
    (self 1)
    (+ (* 10 x) r.a)))

(define (main) : i64
  (let
    [s (S 1 2 3 4)]
    (set!
      self
      (lambda ([n : i64]) : i64
        (if (= n 1)
          (with ([o s drop-s]) (set! o.a 5) 0)
          (hold (& s)))))
    (self 0)))