;; SPMD enum `let`/`match` evaluation order (#12902): binding or matching an
;; enum array element in `foreach` preserves the value read before a mutation.
(defenum E
  (P i64)
  (Q i64))

(defenum E3
  (P3 i64)
  (Q3 i64)
  (R3 i64))

(define (init-e [es : (&mut es (__tl_dyn-array E))]) : unit
  (let
    [k : i64 0]
    (while (< k 16)
      (set!
        (array-ref es k)
        (if (= (% k 2) 0)
          (P k)
          (Q k)))
      (set! k (+ k 1)))))

(define (change-e [es : (&mut es (__tl_dyn-array E))]) : unit
  (let
    [k : i64 0]
    (while (< k 16)
      (set! (array-ref es k) (Q 100))
      (set! k (+ k 1)))))

(define (change-slice [es : (&mut es (Slice E))]) : unit
  (let
    [k : i64 0]
    (while (< k (array-length es))
      (set! (array-ref es k) (Q 100))
      (set! k (+ k 1)))))

(define (change-e3 [es : (&mut es (__tl_dyn-array E3))]) : unit
  (let
    [k : i64 0]
    (while (< k 8)
      (set! (array-ref es k) (R3 99))
      (set! k (+ k 1)))))

(define (fill-orig
  [es : (&mut es (__tl_dyn-array E))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [e (array-ref es i)]
      (change-e es)
      (match e
        [(P x) (set! (array-ref out i) (+ x 1))]
        [(Q x) (set! (array-ref out i) (+ x 2))]))))

(define (fill-slice
  [es : (&mut es (Slice E))]
  [out : (&mut out (Slice i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [e (array-ref es i)]
      (change-slice es)
      (match e
        [(P x) (set! (array-ref out i) (+ x 1))]
        [(Q x) (set! (array-ref out i) (+ x 2))]))))

(define (fill-nested
  [es : (&mut es (__tl_dyn-array E))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [e (array-ref es i)]
      (let
        [e2 e]
        (change-e es)
        (match e2
          [(P x) (set! (array-ref out i) (+ x 1))]
          [(Q x) (set! (array-ref out i) (+ x 2))])))))

(define (fill-multi
  [es : (&mut es (__tl_dyn-array E3))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (match (array-ref es i)
      [(P3 x)
        (begin
          (change-e3 es)
          (set! (array-ref out i) (+ x 1)))]
      [(Q3 x) (set! (array-ref out i) (+ x 2))]
      [(R3 x) (set! (array-ref out i) (+ x 3))])))

(define (check-e [out : (& out (__tl_dyn-array i64))] [n : i64]) : bool
  (when (!= (array-ref out 0) 1) (return false))
  (let
    [k : i64 1]
    (while (< k n)
      (when (!= (array-ref out k) 102) (return false))
      (set! k (+ k 1))))
  true)

(define (main) : i64
  (let
    [es : (__tl_dyn-array E) (__tl_make-array E 16)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    [es3 : (__tl_dyn-array E3) (__tl_make-array E3 8)]
    [k : i64 0]
    (init-e (&mut es))
    (fill-orig (&mut es) (&mut out) 1)
    (when (not (check-e (& out) 1)) (return 1))
    (init-e (&mut es))
    (fill-orig (&mut es) (&mut out) 8)
    (when (not (check-e (& out) 8)) (return 2))
    (init-e (&mut es))
    (fill-slice (slice-mut-view es 0 16) (slice-mut-view out 0 16) 1)
    (when (not (check-e (& out) 1)) (return 3))
    (init-e (&mut es))
    (fill-slice (slice-mut-view es 0 16) (slice-mut-view out 0 16) 8)
    (when (not (check-e (& out) 8)) (return 4))
    (init-e (&mut es))
    (fill-nested (&mut es) (&mut out) 8)
    (when (not (check-e (& out) 8)) (return 5))
    (while (< k 8)
      (set!
        (array-ref es3 k)
        (cond [(= (% k 3) 0) (Q3 k)] [(= (% k 3) 1) (P3 k)] [else (R3 k)]))
      (set! k (+ k 1)))
    (fill-multi (&mut es3) (&mut out) 8)
    (when (or (!= (array-ref out 0) 2) (!= (array-ref out 1) 2)) (return 6))
    (set! k 2)
    (while (< k 8)
      (when (!= (array-ref out k) 102) (return 7))
      (set! k (+ k 1)))
    42))