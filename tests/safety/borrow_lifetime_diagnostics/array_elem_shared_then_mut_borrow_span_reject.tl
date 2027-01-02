(define (use2 [a : (& a i64)] [b : (&mut b i64)]) : unit
  (set! (deref b) (+ (deref a) 1)))

(define (main) : i64
  (let
    [arr : (Array i64 2) (array 10 20)]
    (use2 (& (array-ref arr 0)) (&mut (array-ref arr 1)))
    (array-ref arr 1)))