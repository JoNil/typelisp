(defstruct Tree
  (left (Box i64))
  (right i64))

(defstruct VecTree
  (left (__tl_dyn-array i64))
  (right i64))

(define (grow [x : (Box i64)]) : (Box i64)
  (box (+ (deref x) 10)))

(define (grow-vec! [v : (&mut (__tl_dyn-array i64))]) : (__tl_dyn-array i64)
  (__tl_array-push! v 10)
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (set! (array-ref out 0) (array-ref v 1))
    out))

(define (main) : i64
  (let
    [b : (Box Tree) (box (Tree (box 5) 2))]
    [v : (Box VecTree) (box (VecTree (__tl_make-array i64 1) 0))]
    [d : (Box (__tl_dyn-array i64)) (box (__tl_make-array i64 1))]
    (set! (deref b).left (grow (replace! (deref b).left (box 0))))
    (set! (deref v).left (grow-vec! (&mut (deref v).left)))
    (set!
      (array-ref (deref d) 0)
      (begin
        (__tl_array-push! (deref d) 5)
        10))
    (+
      (deref (deref b).left)
      (+
        (deref b).right
        (+
          (array-ref (deref v).left 0)
          (+ (array-ref (deref d) 0) (array-ref (deref d) 1)))))))