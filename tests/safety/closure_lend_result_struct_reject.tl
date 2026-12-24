;; The borrow leaves inside a returned struct.
(defstruct Z
  (:lifetimes p)
  (r (& p i64))
  (k i64))

(define (go [h : (&mut p i64)] [z : (&mut q (Z p))]) : i64
  (let
    [w
      (lambda () : (Z p)
        (begin
          (set! (deref h) (+ (deref h) 1))
          (Z (& (deref h)) 1)))]
    (let
      [a (w)]
      [b (w)]
      (+ (deref a.r) (deref b.r)))))

(define (use [c : (&mut p i64)] [d : (& p i64)]) : i64
  (let
    [z (Z d 1)]
    (go c (&mut z))))

(define (main) : i64
  (let
    [c : i64 7]
    [d : i64 7]
    (use (&mut c) (& d))))