;; The reference is a field of a captured struct, reached through a box.
(defstruct Z
  (:lifetimes p)
  (r (& p i64))
  (k i64))

(defstruct T
  (:lifetimes p)
  (m (&mut p i64))
  (k i64))

(define (go [h : (&mut p i64)] [z : (&mut q (Z p))]) : i64
  (let
    [t (box (T h 1))]
    [w
      (lambda () : unit
        (set! z.r (& (deref (deref t).m))))]
    (begin
      (w)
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