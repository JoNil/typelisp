;; Passed on, the closure could be called more than once.
(defstruct Z
  (:lifetimes p)
  (r (& p i64))
  (k i64))

(define (twice [f : (-> i64)]) : i64
  (begin
    (f)
    (f)))

(define (go [h : (&mut p i64)] [z : (&mut q (Z p))]) : i64
  (let
    [w
      (lambda () : i64
        (begin
          (set! (deref h) (+ (deref h) 1))
          (begin
            (set! z.r (& (deref h)))
            7)))]
    (twice w)))

(define (use [c : (&mut p i64)] [d : (& p i64)]) : i64
  (let
    [z (Z d 1)]
    (go c (&mut z))))

(define (main) : i64
  (let
    [c : i64 7]
    [d : i64 7]
    (use (&mut c) (& d))))