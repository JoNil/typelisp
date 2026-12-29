;; The lent borrow keeps its referent borrowed after the one call.
(define (go [c : (&mut p i64)]) : i64
  (let
    [h (&mut (deref c))]
    [w
      (lambda () : (& p i64)
        (& (deref h)))]
    [r (w)]
    (set! (deref c) 9)
    (deref r)))

(define (main) : i64
  (let
    [c : i64 7]
    (go (&mut c))))