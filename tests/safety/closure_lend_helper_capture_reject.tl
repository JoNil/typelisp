;; The captured reference itself goes to a function that stores a reborrow of it.
(defstruct Z
  (:lifetimes p)
  (r (&mut p i64))
  (k i64))

(define (put [z : (&mut q (Z p))] [v : (&mut p i64)]) : unit
  (set! z.r (&mut (deref v))))

(define (go [h : (&mut p i64)] [z : (&mut q (Z p))]) : i64
  (let
    [w
      (lambda () : unit
        (begin
          (set! (deref h) (+ (deref h) 1))
          (put z h)))]
    (begin
      (w)
      (w)
      7)))

(define (use [c : (&mut p i64)] [d : (&mut p i64)]) : i64
  (let
    [z (Z d 1)]
    (go c (&mut z))))

(define (main) : i64
  (let
    [c : i64 7]
    [d : i64 7]
    (use (&mut c) (&mut d))))