;; Stored in a struct, the closure could be called more than once.
(defstruct Z
  (:lifetimes p)
  (r (& p i64))
  (k i64))

(defstruct H
  (f (-> i64))
  (k i64))

(define (go [h : (&mut p i64)] [z : (&mut q (Z p))]) : i64
  (let
    [w
      (lambda () : i64
        (begin
          (set! (deref h) (+ (deref h) 1))
          (begin
            (set! z.r (& (deref h)))
            7)))]
    (let
      [s (H w 1)]
      (begin
        (s.f)
        (s.f)))))

(define (use [c : (&mut p i64)] [d : (& p i64)]) : i64
  (let
    [z (Z d 1)]
    (go c (&mut z))))

(define (main) : i64
  (let
    [c : i64 7]
    [d : i64 7]
    (use (&mut c) (& d))))