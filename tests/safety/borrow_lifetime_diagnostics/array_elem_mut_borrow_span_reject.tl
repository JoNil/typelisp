(define (bump2 [a : (&mut a i64)] [b : (&mut b i64)]) : unit
  (set! (deref a) (+ (deref a) 1))
  (set! (deref b) (+ (deref b) 2)))

(define (main) : i64
  (let
    [arr : (Array i64 2) (array 10 20)]
    (bump2 (&mut (array-ref arr 0)) (&mut (array-ref arr 1)))
    (+ (array-ref arr 0) (array-ref arr 1))))