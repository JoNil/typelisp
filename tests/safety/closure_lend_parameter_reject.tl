;; Each call stores a borrow of the same storage in another place.
(defstruct Z
  (:lifetimes p)
  (r (& p i64))
  (k i64))

(define (go [h : (&mut p i64)] [z : (&mut q (Z p))] [y : (&mut s (Z p))]) : i64
  (let
    [w
      (lambda ([to : (&mut e (Z p))]) : unit
        (begin
          (set! (deref h) (+ (deref h) 1))
          (set! to.r (& (deref h)))))]
    (begin
      (w z)
      (w y)
      (deref z.r))))

(define (use [c : (&mut p i64)] [d : (& p i64)]) : i64
  (let
    [z (Z d 1)]
    [y (Z d 1)]
    (go c (&mut z) (&mut y))))

(define (main) : i64
  (let
    [c : i64 7]
    [d : i64 7]
    (use (&mut c) (& d))))