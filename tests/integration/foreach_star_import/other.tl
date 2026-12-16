(define (add [x : i64]) : i64
  (+ x 100))

(define (wide [x : i64]) : i64
  (let
    [p : i64 (+ (* x 3) 1)]
    [q : i64 (+ (* p 5) x)]
    [r : i64 (- q (* x 15))]
    [s : i64 (+ r (* p 2))]
    [t : i64 (- s (* x 6))]
    [u : i64 (- t x)]
    [w : i64 (+ u x)]
    (if (> w 1000000)
      (- w 7)
      (+ (- w 7) 100))))