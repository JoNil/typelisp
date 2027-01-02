;; Two SPMD bodies before the helper they call, one of them twice, and a helper
;; that calls a helper. A check of a body types the helper's `p.a` for itself, and
;; the helper's own check and its lowering find it as it was written.
(defstruct P
  (a i64)
  (b i64))

(define (fill [p : P] [out : (&mut out (__tl_dyn-array i64))]) : unit
  (foreach
    ([i : i64 0 8])
    (set! (array-ref out i) (+ (scaled p i) (scaled p 1)))))

(define (add-each [p : P] [out : (&mut out (__tl_dyn-array i64))]) : unit
  (foreach
    ([i : i64 0 8])
    (set! (array-ref out i) (+ (array-ref out i) (scaled p i)))))

(define (scaled [p : P] [x : i64]) : i64
  (+ (* p.a x) (offset p)))

(define (offset [p : P]) : i64
  p.b)

(define (main) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    [p : P (P 2 4)]
    (fill p (&mut out))
    (add-each p (&mut out))
    ;; 14 + 4, 2 + 4, 14 + 4, and `scaled` where it is called alone.
    (if (= (scaled p 7) 18)
      (array-ref out 7)
      0)))