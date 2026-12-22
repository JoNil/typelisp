;; #12542: binding a captured `&mut` to another referent writes the capture.
(define (rebind [m : (&mut r i64)] [n : (&mut r i64)]) : i64
  (let
    [f
      (lambda () : i64
        (set! m n)
        0)]
    (f)))

(define (main) : i64
  (let
    [x : i64 1]
    [y : i64 2]
    (rebind (&mut x) (&mut y))))