;; The borrow is of an element behind the captured reference.
(define (go [h : (&mut p (Array i64 2))]) : i64
  (let
    [w
      (lambda ([n : i64]) : (& p i64)
        (begin
          (set! (array-ref (deref h) 0) n)
          (& (array-ref (deref h) 0))))]
    [a (w 7)]
    [b (w 9)]
    (+ (deref a) (deref b))))

(define (main) : i64
  (let
    [c : (Array i64 2) (array 1 2)]
    (go (&mut c))))