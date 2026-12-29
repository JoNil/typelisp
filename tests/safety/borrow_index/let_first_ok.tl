;; The rewrites of `nested_assign_reject`, `boxed_grow_reject`,
;; `outer_grow_reject` and `called_function_reject`: the index runs before the
;; borrow.
(define (grow! [v : (&mut (__tl_dyn-array i64))]) : i64
  (__tl_array-push! v 5)
  (__tl_array-push! v 5)
  (__tl_array-push! v 5)
  0)

(define (swap!
  [x : (&mut (Box (Array i64 2)))]
  [y : (&mut (Box (Array i64 2)))]) : i64
  (let
    [o (replace! (deref x) (box (array 0 0)))]
    (set! (deref x) (replace! (deref y) o))
    1))

(define (nested-assign) : i64
  (let
    [m : (Array (Array i64 2) 2) (array (array 1 2) (array 3 4))]
    (let
      [i
        (begin
          (set! (array-ref m 0) (array 5 6))
          1)]
      [x (&mut (array-ref (array-ref m 0) i))]
      (+= (deref x) 3))
    (array-ref (array-ref m 0) 1)))

(define (boxed-grow) : i64
  (let
    [b : (Box (__tl_dyn-array i64)) (box (__tl_make-array i64 1))]
    (let
      [i (grow! (&mut (deref b)))]
      [x (&mut (array-ref (deref b) i))]
      (set! (deref x) 10))
    (array-ref (deref b) 0)))

(define (outer-grow) : i64
  (let
    [m : (__tl_dyn-array (Array i64 1)) (__tl_make-array (Array i64 1) 1)]
    (let
      [i : i64
        (begin
          (__tl_array-push! m (array 5))
          (__tl_array-push! m (array 5))
          0)]
      [x (&mut (array-ref (array-ref m 0) i))]
      (set! (deref x) 11))
    (array-ref (array-ref m 0) 0)))

(define (swapped) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (let
      [i (swap! (&mut b) (&mut c))]
      [x (&mut (array-ref (deref b) i))]
      (set! (deref x) 12))
    (+ (array-ref (deref b) 1) (array-ref (deref c) 1))))

(define (main) : i64
  (+ (nested-assign) (+ (boxed-grow) (+ (outer-grow) (swapped)))))