;; An inner closure stores the borrow: the outer one is called twice.
(defstruct Z
  (:lifetimes p)
  (r (& p i64))
  (k i64))

(define (go [h : (&mut p i64)] [z : (&mut q (Z p))]) : i64
  (let
    [w
      (lambda () : unit
        (let
          [g (&mut (deref h))]
          [y (&mut (deref z))]
          [i
            (lambda () : unit
              (set! y.r (& (deref g))))]
          (i)))]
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