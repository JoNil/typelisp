;; A shared borrow is lent as a mutable one is: the second call writes `h`.
(defstruct Z
  (:lifetimes p)
  (r (& p i64))
  (k i64))

(define (go [h : (&mut p i64)] [z : (&mut q (Z p))]) : i64
  (let
    [w
      (lambda () : (& p i64)
        (begin
          (set! (deref h) (+ (deref h) 1))
          (& (deref h))))]
    (let
      [a (w)]
      [b (w)]
      (+ (deref a) (deref b)))))

(define (use [c : (&mut p i64)] [d : (& p i64)]) : i64
  (let
    [z (Z d 1)]
    (go c (&mut z))))

(define (main) : i64
  (let
    [c : i64 7]
    [d : i64 7]
    (use (&mut c) (& d))))