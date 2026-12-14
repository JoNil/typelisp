(defstruct It
  (n i64))

(defenum Step
  (Item i64)
  (Done))

(define (into-iterator [i : It]) : It
  i)

(define (into-next [i : (&mut i It)]) : Step
  (if (> i.n 3)
    Done
    (begin
      (+= i.n 1)
      (Step.Item i.n))))

(define (main) : i64
  (let
    [s : i64 0]
    (for [a.b : i64 (It 0)]
      (+= s 1))
    s))