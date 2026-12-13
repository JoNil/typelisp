;; #11671: lambdas that functions and other lambdas call by name answer alone for the calls; one elsewhere stores.
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (bump [k : (&mut HS)]) : unit
  (let
    [one
      (lambda ([m : (&mut HS)]) : unit
        (set! m.n (+ m.n 1)))]
    [again one]
    (one k)
    (again k)))

(define (main) : i64
  (let
    [k (HS "" 0)]
    [store
      (lambda ([m : (&mut HS)]) : unit
        (set! m.s (string.append "ab" "cd")))]
    [ten
      (lambda ([m : (&mut HS)]) : unit
        (set! m.n (+ m.n 10)))]
    [forty
      (lambda ([m : (&mut HS)]) : unit
        (begin
          (ten m)
          (ten m)
          (ten m)
          (ten m)))]
    (store (&mut k))
    (with-arena z (bump (&mut k)))
    (with-scratch (forty (&mut k)))
    (if (string.eq (& k.s) "abcd")
      k.n
      1)))