;; A call in one branch and another after it.
(defstruct Z
  (:lifetimes p)
  (r (& p i64))
  (k i64))

(define (go [h : (&mut p i64)] [z : (&mut q (Z p))]) : i64
  (let
    [k : i64 z.k]
    [w
      (lambda () : unit
        (begin
          (set! (deref h) (+ (deref h) 1))
          (set! z.r (& (deref h)))))]
    (begin
      (if (> k 0)
        (w)
        unit)
      (w)
      7)))

(define (use [c : (&mut p i64)] [d : (& p i64)]) : i64
  (let
    [z (Z d 1)]
    (go c (&mut z))))

(define (main) : i64
  (let
    [c : i64 7]
    [d : i64 7]
    (use (&mut c) (& d))))