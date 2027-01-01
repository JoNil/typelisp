;; `(__tl_array-data g)` takes the data pointer of the global array itself: it is no
;; safe read of `g`.
(import parts)

(define g : (__tl_dyn-array i64)
  (__tl_make-array i64 3))

(define (callee) : i64
  (unsafe
    (ptr-read (__tl_array-data g))))

(parts.far-apart)

(define (use [r : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [n : i64 (callee)]
    (+ n (array-length r))))

(define (main) : i64
  (use (&mut g)))