; A parameter or local of function type hides a top-level function of the same
; name inside `foreach`, as it does outside (#11871). Each section calls the
; bound value with a uniform argument; `main` returns the number of the first
; section that ran another function, or 42.
;; The `_` modules are loaded for the functions `recognized-callees?` hides.
(import stdlib.atomic as _atomic)
(import stdlib.iterator)
(import stdlib.math as _math)

(define (g [_x : f32]) : f32
  2.0)

(define (one [_x : f32]) : f32
  1.0)

;; Same name as the bound values below, with another signature.
(define (h [x : i64] [y : i64]) : i64
  (+ x y))

(define (inc [x : i64]) : i64
  (+ x 1))

(define (double [x : i64]) : i64
  (* x 2))

(define (helper-param [g : (-> f32 f32)] [x : f32]) : f32
  (g x))

(define (helper-let [x : f32]) : f32
  (let
    [g : (-> f32 f32) one]
    (g x)))

;; The caller's `inc` must not hide the one this helper calls.
(define (calls-global-inc [x : i64]) : i64
  (inc x))

(defenum Chosen
  (Fn (-> i64 i64)))

(define (filled) : (__tl_dyn-array f32)
  (__tl_make-array f32 19))

(define (all-f32? [xs : (& (__tl_dyn-array f32))] [want : f32]) : bool
  (for [i (iterator.range 0 (array-length xs))]
    (when (!= (array-ref xs i) want) (return false)))
  true)

(define (all-i64? [xs : (& (__tl_dyn-array i64))] [want : i64]) : bool
  (for [i (iterator.range 0 (array-length xs))]
    (when (!= (array-ref xs i) want) (return false)))
  true)

(define (let-callee?) : bool
  (let
    [g : (-> f32 f32)
      (lambda ([_x : f32]) : f32
        1.0)]
    [out : (__tl_dyn-array f32) (filled)]
    (foreach ([i : i64 0 19]) (set! (array-ref out i) (g (ann 0.0 : f32))))
    (all-f32? (& out) 1.0)))

(define (param-callee? [g : (-> f32 f32)]) : bool
  (let
    [out : (__tl_dyn-array f32) (filled)]
    (foreach ([i : i64 0 19]) (set! (array-ref out i) (g (ann 0.0 : f32))))
    (all-f32? (& out) 1.0)))

(define (let-other-signature?) : bool
  (let
    [h : (-> f32 f32) one]
    [out : (__tl_dyn-array f32) (filled)]
    (foreach ([i : i64 0 19]) (set! (array-ref out i) (h (ann 0.0 : f32))))
    (all-f32? (& out) 1.0)))

(define (param-other-signature? [h : (-> f32 f32)]) : bool
  (let
    [out : (__tl_dyn-array f32) (filled)]
    (foreach ([i : i64 0 19]) (set! (array-ref out i) (h (ann 0.0 : f32))))
    (all-f32? (& out) 1.0)))

(define (helper-param-callee?) : bool
  (let
    [out : (__tl_dyn-array f32) (filled)]
    (foreach
      ([i : i64 0 19])
      (set! (array-ref out i) (helper-param one (ann 0.0 : f32))))
    (all-f32? (& out) 1.0)))

(define (helper-let-callee?) : bool
  (let
    [out : (__tl_dyn-array f32) (filled)]
    (foreach
      ([i : i64 0 19])
      (set! (array-ref out i) (helper-let (ann 0.0 : f32))))
    (all-f32? (& out) 1.0)))

(define (body-let-callee?) : bool
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 19)]
    (foreach
      ([i : i64 0 19])
      (let
        [inc : (-> i64 i64) double]
        (set! (array-ref out i) (inc 100))))
    (all-i64? (& out) 200)))

(define (captured-callee? [inc : (-> i64 i64)]) : bool
  (let
    [run : (-> bool)
      (lambda () : bool
        (let
          [out : (__tl_dyn-array i64) (__tl_make-array i64 19)]
          (foreach ([i : i64 0 19]) (set! (array-ref out i) (inc 100)))
          (all-i64? (& out) 200)))]
    (run)))

(define (match-callee? [chosen : Chosen]) : bool
  (match chosen
    [(Chosen.Fn inc)
      (let
        [out : (__tl_dyn-array i64) (__tl_make-array i64 19)]
        (foreach ([i : i64 0 19]) (set! (array-ref out i) (inc 100)))
        (all-i64? (& out) 200))]))

(define (rank-2-callee? [inc : (-> i64 i64)]) : bool
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 33)]
    (foreach
      ([y : i64 0 3] [x : i64 0 11])
      (set! (array-ref out (+ (* y 11) x)) (inc 100)))
    (all-i64? (& out) 200)))

(define (scan-body-callee? [inc : (-> i64 i64)]) : bool
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 5)]
    (spmd-scan
      sum
      ([i : i64 0 5] [prefix : i64 0])
      i
      (set! (array-ref out i) (+ prefix (inc 100))))
    (= (array-ref out 4) 210)))

;; Names the SPMD lowering also recognizes as math and atomic operations.
(define (recognized-callees?
  [f64-sqrt : (-> i64 i64)]
  [f64-to-bits : (-> i64 i64)]
  [i64-min : (-> i64 i64)]
  [atomic-i64-load : (-> i64 i64)]) : bool
  (let
    [a : (__tl_dyn-array i64) (__tl_make-array i64 19)]
    [b : (__tl_dyn-array i64) (__tl_make-array i64 19)]
    [c : (__tl_dyn-array i64) (__tl_make-array i64 19)]
    [d : (__tl_dyn-array i64) (__tl_make-array i64 19)]
    (foreach ([i : i64 0 19]) (set! (array-ref a i) (f64-sqrt 100)))
    (foreach ([i : i64 0 19]) (set! (array-ref b i) (f64-to-bits 100)))
    (foreach ([i : i64 0 19]) (set! (array-ref c i) (i64-min 100)))
    (foreach ([i : i64 0 19]) (set! (array-ref d i) (atomic-i64-load 100)))
    (and
      (all-i64? (& a) 200)
      (all-i64? (& b) 200)
      (all-i64? (& c) 200)
      (all-i64? (& d) 200))))

(define (helper-keeps-global? [inc : (-> i64 i64)]) : bool
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 19)]
    (foreach ([i : i64 0 19]) (set! (array-ref out i) (calls-global-inc i)))
    (and (= (array-ref out 18) 19) (= (inc 18) 36))))

;; Control: nothing hides `inc`, so a varying call is the global helper.
(define (unshadowed-map [out : (&mut out (__tl_dyn-array i64))] [n : i64]) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref out i) (inc i))))

(define (unshadowed?) : bool
  (let
    [a : (__tl_dyn-array i64) (__tl_make-array i64 19)]
    [b : (__tl_dyn-array i64) (__tl_make-array i64 3)]
    (unshadowed-map (&mut a) 19)
    (unshadowed-map (&mut b) 3)
    (and (= (array-ref a 18) 19) (= (array-ref b 2) 3))))

(define (main) : i64
  (cond
    [(not (let-callee?)) 1]
    [(not (param-callee? one)) 2]
    [(not (let-other-signature?)) 3]
    [(not (param-other-signature? one)) 4]
    [(not (helper-param-callee?)) 5]
    [(not (helper-let-callee?)) 6]
    [(not (body-let-callee?)) 7]
    [(not (captured-callee? double)) 8]
    [(not (match-callee? (Chosen.Fn double))) 9]
    [(not (rank-2-callee? double)) 10]
    [(not (scan-body-callee? double)) 11]
    [(not (recognized-callees? double double double double)) 12]
    [(not (helper-keeps-global? double)) 13]
    [(not (unshadowed?)) 14]
    [else 42]))