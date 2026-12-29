;; A mutating primitive inside a primitive index (`array` + `length`) must
;; still hold the box behind `b`.
(define (go [b : (&mut (Box (Array i64 2)))] [c : (Box (Array i64 2))]) : i64
  (let
    [x
      (&mut
        (array-ref (deref (deref b)) (- (length (array (set! (deref b) c))) 1)))]
    (deref x)))

(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 11 22))]
    [c : (Box (Array i64 2)) (box (array 55 66))]
    (go (&mut b) c)))