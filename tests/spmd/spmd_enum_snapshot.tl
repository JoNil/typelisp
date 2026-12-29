;; SPMD varying enum snapshotting (#12902): `let` and `match` on enum array
;; elements snapshot active lanes into private stack storage so later writes
;; or calls cannot alias them, without touching inactive lanes out of bounds.
(defenum E
  (P i64)
  (Q i64))

(defenum E3
  (P3 i64)
  (Q3 i64)
  (R3 i64))

(defenum TagOnly
  (TagA)
  (TagB)
  (TagC))

;; 208 bytes (> lower-inline-copy-threshold = 176), so even a single lane or
;; SSE2 gang routes through `tl_memcpy`.
(defenum BigE
  (BigA i64 (Array i64 24))
  (BigB i64 (Array i64 24)))

;; 40 bytes: CopyBytes on SSE2 (80 B) and AVX2 (160 B), tl_memcpy on AVX-512 (320 B).
(defenum MedE
  (MedA i64 i64 i64 i64)
  (MedB i64 i64 i64 i64))

(define (change-e [es : (&mut es (__tl_dyn-array E))]) : unit
  (let
    [k : i64 0]
    (while (< k (array-length (deref es)))
      (set! (array-ref es k) (Q 100))
      (set! k (+ k 1)))))

(define (change-e3 [es : (&mut es (__tl_dyn-array E3))]) : unit
  (let
    [k : i64 0]
    (while (< k (array-length (deref es)))
      (set! (array-ref es k) (R3 99))
      (set! k (+ k 1)))))

;; Original #12902 repro shape: call mutates `es` between `let` and `match`.
(define (fill-orig-12902
  [es : (&mut es (__tl_dyn-array E))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [e (array-ref es i)]
      (begin
        (change-e es)
        (match e
          [(P x) (set! (array-ref out i) (+ x 1))]
          [(Q x) (set! (array-ref out i) (+ x 2))])))))

;; Nested `let [e2 e]` with zero-copy reuse on `Var` in NativeMasked.
(define (fill-nested-let-masked
  [es : (& es (__tl_dyn-array E))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [e (array-ref es i)]
      (let
        [e2 e]
        (match e2
          [(P x) (set! (array-ref out i) (+ x 1))]
          [(Q x) (set! (array-ref out i) (+ x 2))])))))

;; Nested `let [e2 e]` with mutation before `match`.
(define (fill-nested-let-mutated
  [es : (&mut es (__tl_dyn-array E))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [e (array-ref es i)]
      (let
        [e2 e]
        (begin
          (change-e es)
          (match e2
            [(P x) (set! (array-ref out i) (+ x 1))]
            [(Q x) (set! (array-ref out i) (+ x 2))]))))))

;; Multi-arm `match (array-ref es i)` in NativeMasked (direct ArrayRef scrutinee).
(define (fill-multi-arm-masked
  [es : (& es (__tl_dyn-array E3))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref es i)
        [(P3 x) (+ x 1)]
        [(Q3 x) (+ x 2)]
        [(R3 x) (+ x 3)]))))

;; Multi-arm `match (array-ref es i)` where an earlier arm mutates `es`.
(define (fill-multi-arm-mutated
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

;; Out-of-line SPMD helper reading a varying enum lane; called under a masked
;; branch so `lower-avx2-enum-snapshot-gang` executes with `(Some mask)` and
;; `gang-checked? = true` on a tight-length array.
(define (read-enum-step [es : (& es (__tl_dyn-array E))] [idx : i64]) : i64
  (let
    [e (array-ref es idx)]
    (match e
      [(P x) (+ x 1)]
      [(Q x) (+ x 2)])))

;; `let [e (array-ref es i)]` held live across a varying `while` loop verifies
;; static stack slot reuse across many iterations without corruption.
(define (fill-while-reuse
  [es : (& es (__tl_dyn-array E))]
  [steps : (& steps (__tl_dyn-array i64))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [e (array-ref es i)]
      (begin
        (set! (array-ref out i) 0)
        (while (< (array-ref out i) (array-ref steps i))
          (set!
            (array-ref out i)
            (+
              (array-ref out i)
              (match e
                [(P x) (+ x 1)]
                [(Q x) (+ x 2)]))))))))

;; Tight-length array under a masked branch (`match (< i limit)`): lanes with
;; `i >= limit` are inactive and out of bounds of `es` (`len(es) == limit` while
;; `foreach` runs `0..n`).
(define (fill-tight-if-mask
  [es : (& es (__tl_dyn-array E))]
  [out : (&mut out (__tl_dyn-array i64))]
  [limit : i64]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [pad : i64 (+ i 3)]
      (set!
        (array-ref out i)
        (match (< i limit)
          [true (+ (read-enum-step es i) pad)]
          [_ (+ pad 7)])))))

;; Large enum (`lanes * sizeof(BigE) > 176` on every SIMD backend) with live
;; vector values held across the snapshot `tl_memcpy`.
(define (fill-big-enum
  [es : (& es (__tl_dyn-array BigE))]
  [extra : (& extra (__tl_dyn-array i64))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [live1 : i64 (+ (array-ref extra i) i)]
      [live2 : i64 (* (+ i 3) 7)]
      [e (array-ref es i)]
      (set!
        (array-ref out i)
        (+
          (+ live1 live2)
          (match e
            [(BigA x _) (+ x 1)]
            [(BigB x _) (+ x 2)]))))))

;; Medium enum (CopyBytes on SSE2/AVX2, tl_memcpy on AVX-512) with live vectors.
(define (fill-med-enum
  [es : (& es (__tl_dyn-array MedE))]
  [extra : (& extra (__tl_dyn-array i64))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [live : i64 (+ (array-ref extra i) (* i 5))]
      [e (array-ref es i)]
      (set!
        (array-ref out i)
        (+
          live
          (match e
            [(MedA a _ _ d) (+ a d)]
            [(MedB a _ _ d) (- d a)]))))))

;; Tag-only enum (8 bytes, < 16 B CopyBytes path).
(define (fill-tag-only
  [es : (& es (__tl_dyn-array TagOnly))]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (let
      [e (array-ref es i)]
      (set!
        (array-ref out i)
        (match e
          [TagA 10]
          [TagB 20]
          [TagC 30])))))

(define (check-orig-12902) : bool
  (let
    [es1 : (__tl_dyn-array E) (__tl_make-array E 16)]
    [out1 : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    [k : i64 0]
    (while (< k 16)
      (set!
        (array-ref es1 k)
        (if (= (% k 2) 0)
          (P k)
          (Q k)))
      (set! k (+ k 1)))
    (fill-orig-12902 (&mut es1) (&mut out1) 1)
    (when (!= (array-ref out1 0) 1) (return false))
    (set! k 0)
    (while (< k 16)
      (set!
        (array-ref es1 k)
        (if (= (% k 2) 0)
          (P k)
          (Q k)))
      (set! k (+ k 1)))
    (fill-orig-12902 (&mut es1) (&mut out1) 13)
    (when (!= (array-ref out1 0) 1) (return false))
    (set! k 1)
    (while (< k 13)
      (when (!= (array-ref out1 k) 102) (return false))
      (set! k (+ k 1)))
    true))

(define (check-nested-let) : bool
  (let
    [es : (__tl_dyn-array E) (__tl_make-array E 13)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 13)]
    [k : i64 0]
    (while (< k 13)
      (set!
        (array-ref es k)
        (if (= (% k 2) 0)
          (P k)
          (Q k)))
      (set! k (+ k 1)))
    (fill-nested-let-masked (& es) (&mut out) 13)
    (set! k 0)
    (while (< k 13)
      (let
        [want : i64
          (if (= (% k 2) 0)
            (+ k 1)
            (+ k 2))]
        (when (!= (array-ref out k) want) (return false)))
      (set! k (+ k 1)))
    (fill-nested-let-mutated (&mut es) (&mut out) 13)
    (when (!= (array-ref out 0) 1) (return false))
    (set! k 1)
    (while (< k 13)
      (when (!= (array-ref out k) 102) (return false))
      (set! k (+ k 1)))
    true))

(define (check-multi-arm) : bool
  (let
    [es : (__tl_dyn-array E3) (__tl_make-array E3 13)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 13)]
    [k : i64 0]
    (while (< k 13)
      (set!
        (array-ref es k)
        (cond [(= (% k 3) 0) (Q3 k)] [(= (% k 3) 1) (P3 k)] [else (R3 k)]))
      (set! k (+ k 1)))
    (fill-multi-arm-masked (& es) (&mut out) 13)
    (set! k 0)
    (while (< k 13)
      (let
        [want : i64
          (cond [(= (% k 3) 0) (+ k 2)] [(= (% k 3) 1) (+ k 1)] [else (+ k 3)])]
        (when (!= (array-ref out k) want) (return false)))
      (set! k (+ k 1)))
    (fill-multi-arm-mutated (&mut es) (&mut out) 13)
    ;; Lane 0 sees (Q3 0) -> 2, lane 1 sees (P3 1) -> 2 and sets all to (R3 99),
    ;; lanes 2..12 see (R3 99) -> 102.
    (when (!= (array-ref out 0) 2) (return false))
    (when (!= (array-ref out 1) 2) (return false))
    (set! k 2)
    (while (< k 13)
      (when (!= (array-ref out k) 102) (return false))
      (set! k (+ k 1)))
    true))

(define (check-while-reuse) : bool
  (let
    [es : (__tl_dyn-array E) (__tl_make-array E 13)]
    [steps : (__tl_dyn-array i64) (__tl_make-array i64 13)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 13)]
    [k : i64 0]
    (while (< k 13)
      (set!
        (array-ref es k)
        (if (= (% k 2) 0)
          (P (+ k 1))
          (Q (+ k 1))))
      (set! (array-ref steps k) (* (+ k 1) 120))
      (set! k (+ k 1)))
    (fill-while-reuse (& es) (& steps) (&mut out) 13)
    (set! k 0)
    (while (< k 13)
      (let
        [inc : i64
          (if (= (% k 2) 0)
            (+ k 2)
            (+ k 3))]
        [limit : i64 (* (+ k 1) 120)]
        [acc : i64 0]
        (while (< acc limit)
          (set! acc (+ acc inc)))
        (when (!= (array-ref out k) acc) (return false)))
      (set! k (+ k 1)))
    true))

(define (check-tight-tail-and-if) : bool
  (let
    [n : i64 1]
    (while (<= n 13)
      (let
        [es : (__tl_dyn-array E) (__tl_make-array E n)]
        [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
        [k : i64 0]
        (while (< k n)
          (set!
            (array-ref es k)
            (if (= (% k 2) 0)
              (P (* k 3))
              (Q (* k 5))))
          (set! k (+ k 1)))
        (fill-nested-let-masked (& es) (&mut out) n)
        (set! k 0)
        (while (< k n)
          (let
            [want : i64
              (if (= (% k 2) 0)
                (+ (* k 3) 1)
                (+ (* k 5) 2))]
            (when (!= (array-ref out k) want) (return false)))
          (set! k (+ k 1))))
      (set! n (+ n 1))))
  ;; Exact tight length under `if` mask: `es` has length 5 while foreach runs 0..13.
  (let
    [es5 : (__tl_dyn-array E) (__tl_make-array E 5)]
    [out13 : (__tl_dyn-array i64) (__tl_make-array i64 13)]
    [k : i64 0]
    (while (< k 5)
      (set!
        (array-ref es5 k)
        (if (= (% k 2) 0)
          (P (+ k 10))
          (Q (+ k 20))))
      (set! k (+ k 1)))
    (fill-tight-if-mask (& es5) (&mut out13) 5 13)
    (set! k 0)
    (while (< k 13)
      (let
        [pad : i64 (+ k 3)]
        [want : i64
          (if (< k 5)
            (if (= (% k 2) 0)
              (+ (+ k 11) pad)
              (+ (+ k 22) pad))
            (+ pad 7))]
        (when (!= (array-ref out13 k) want) (return false)))
      (set! k (+ k 1))))
  ;; Empty array (length 0) under all-false `if` mask: zero lanes may load.
  (let
    [es0 : (__tl_dyn-array E) (__tl_make-array E 0)]
    [out9 : (__tl_dyn-array i64) (__tl_make-array i64 9)]
    [k : i64 0]
    (fill-tight-if-mask (& es0) (&mut out9) 0 9)
    (while (< k 9)
      (when (!= (array-ref out9 k) (+ k 10)) (return false))
      (set! k (+ k 1))))
  true)

(define (check-big-med-tag) : bool
  (let
    [n : i64 13]
    [bigs : (__tl_dyn-array BigE) (__tl_make-array BigE n)]
    [meds : (__tl_dyn-array MedE) (__tl_make-array MedE n)]
    [tags : (__tl_dyn-array TagOnly) (__tl_make-array TagOnly n)]
    [extra : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [k : i64 0]
    (while (< k n)
      (set! (array-ref extra k) (* (+ k 1) 11))
      (set!
        (array-ref bigs k)
        (if (= (% k 2) 0)
          (BigA (+ k 100) (make-array i64 24))
          (BigB (+ k 200) (make-array i64 24))))
      (set!
        (array-ref meds k)
        (if (= (% k 2) 0)
          (MedA k (+ k 1) (+ k 2) (+ k 30))
          (MedB k (+ k 1) (+ k 2) (+ k 50))))
      (set!
        (array-ref tags k)
        (cond [(= (% k 3) 0) TagA] [(= (% k 3) 1) TagB] [else TagC]))
      (set! k (+ k 1)))
    (fill-big-enum (& bigs) (& extra) (&mut out) n)
    (set! k 0)
    (while (< k n)
      (let
        [live1 : i64 (+ (* (+ k 1) 11) k)]
        [live2 : i64 (* (+ k 3) 7)]
        [val : i64
          (if (= (% k 2) 0)
            (+ k 101)
            (+ k 202))]
        (when (!= (array-ref out k) (+ (+ live1 live2) val)) (return false)))
      (set! k (+ k 1)))
    (fill-med-enum (& meds) (& extra) (&mut out) n)
    (set! k 0)
    (while (< k n)
      (let
        [live : i64 (+ (* (+ k 1) 11) (* k 5))]
        [val : i64
          (if (= (% k 2) 0)
            (+ k (+ k 30))
            (- (+ k 50) k))]
        (when (!= (array-ref out k) (+ live val)) (return false)))
      (set! k (+ k 1)))
    (fill-tag-only (& tags) (&mut out) n)
    (set! k 0)
    (while (< k n)
      (let
        [want : i64 (cond [(= (% k 3) 0) 10] [(= (% k 3) 1) 20] [else 30])]
        (when (!= (array-ref out k) want) (return false)))
      (set! k (+ k 1)))
    true))

(define (main) : i64
  (if (and
    (check-orig-12902)
    (check-nested-let)
    (check-multi-arm)
    (check-while-reuse)
    (check-tight-tail-and-if)
    (check-big-med-tag))
    42
    1))