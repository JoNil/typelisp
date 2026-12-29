;; An array a variable or a reference holds keeps its storage, and so do the
;; elements of a slice: an index may write, replace or grow them.
(define (grow! [v : (&mut (__tl_dyn-array i64))]) : i64
  (__tl_array-push! v 5)
  (__tl_array-push! v 5)
  (__tl_array-push! v 5)
  0)

(defstruct S
  (n i64)
  (v (__tl_dyn-array i64)))

(define shared : (Array i64 2)
  (array 1 2))

(define (renew) : i64
  (set! shared (array 3 1))
  1)

(define (replaced) : i64
  (let
    [v : (Array i64 2) (array 1 2)]
    [w : (Array i64 2) (array 3 2)]
    (let
      [x
        (&
          (array-ref
            v
            (begin
              (set! v w)
              1)))]
      (deref x))))

(define (swapped) : i64
  (let
    [v : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    [w : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (let
      [x
        (&mut
          (array-ref
            v
            (let
              [o v]
              (set! v w)
              (set! w o)
              1)))]
      (set! (deref x) 3))
    (+ (array-ref v 1) (* 10 (array-ref w 1)))))

(define (grown) : i64
  (let
    [v : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (let
      [x (&mut (array-ref v (grow! (&mut v))))]
      (set! (deref x) 4))
    (array-ref v 0)))

(define (field [s : (&mut S)]) : i64
  (let
    [x (&mut (array-ref s.v (grow! (&mut s.v))))]
    (set! (deref x) 5))
  (array-ref s.v 0))

(define (behind [v : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [x (&mut (array-ref v (grow! v)))]
    (set! (deref x) 6))
  (array-ref v 0))

(define (element [s : (&mut (Slice i64))]) : i64
  (let
    [x
      (&mut
        (array-ref
          s
          (begin
            (set! (array-ref s 1) 7)
            1)))]
    (deref x)))

(define (global) : i64
  (let
    [x (& (array-ref shared (renew)))]
    (deref x)))

;; The box is loaded after the index has chosen its element.
(define (box-below) : i64
  (let
    [v : (Array (Box i64) 2) (array (box 0) (box 0))]
    (let
      [x
        (&
          (deref
            (array-ref
              v
              (begin
                (set! (array-ref v 0) (box 14))
                0))))]
      (deref x))))

(define (main) : i64
  (let
    [s (S 0 (__tl_make-array i64 1))]
    [d : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [e : (Array i64 2) (array 0 0)]
    (+
      (replaced)
      (+
        (swapped)
        (+
          (grown)
          (+
            (field (&mut s))
            (+
              (behind (&mut d))
              (+ (element (&mut e)) (+ (global) (box-below))))))))))