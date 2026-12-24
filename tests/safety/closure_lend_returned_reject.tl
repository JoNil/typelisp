;; Each call would return a `&mut` to the same storage (#12952).
(define (go [h : (&mut p i64)]) : i64
  (let
    [w
      (lambda () : (&mut p i64)
        (&mut (deref h)))]
    (let
      [a (w)]
      [b (w)]
      (set! (deref a) 1)
      (set! (deref b) 2)
      (deref a))))

(define (main) : i64
  (let
    [c : i64 7]
    (go (&mut c))))