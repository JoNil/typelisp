;; The same through a function that writes a global.
(define rows : (__tl_dyn-array (__tl_dyn-array i64))
  (table))

(define (renew) : i64
  (set! rows (table))
  1)

(define (table) : (__tl_dyn-array (__tl_dyn-array i64))
  (let
    [m (__tl_make-array (__tl_dyn-array i64) 1)]
    (set! (array-ref m 0) (__tl_make-array i64 2))
    m))

(define (main) : i64
  (let
    [x (&mut (array-ref (array-ref rows 0) (renew)))]
    (set! (deref x) 7)
    (deref x)))