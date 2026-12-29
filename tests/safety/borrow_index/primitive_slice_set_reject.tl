;; A slice element write inside a primitive index (`array` + `length`) must
;; still hold the slice element its borrow goes through.
(define (go [s : (&mut (Slice (Box (Array i64 2))))] [c : (Box (Array i64 2))]) : i64
  (let
    [x
      (&mut
        (array-ref
          (deref (array-ref s 0))
          (- (length (array (set! (array-ref s 0) c))) 1)))]
    (deref x)))

(define (main) : i64
  (let
    [v : (Array (Box (Array i64 2)) 1) (array (box (array 11 22)))]
    [c : (Box (Array i64 2)) (box (array 55 66))]
    (go (&mut v) c)))