;; A fused multiply-add called by its bare name, from a single-name import and
;; from a wildcard import, lowers like the qualified call.
(import stdlib.math.f64-mul-add)
(import stdlib.math.*)

(define (fma64-selected [a : f64] [b : f64] [c : f64]) : f64
  (f64-mul-add a b c))

(define (fma32-wildcard [a : f32] [b : f32] [c : f32]) : f32
  (f32-mul-add a b c))

;; Same type as the calls above, so that the choice in `main` keeps those
;; functions out of line.
(define (first64 [a : f64] [_b : f64] [_c : f64]) : f64
  a)

(define (first32 [a : f32] [_b : f32] [_c : f32]) : f32
  a)

(define (main) : i64
  (let
    [other? : bool (= (program-argc) -1)]
    [wide-fn : (-> f64 f64 f64 f64)
      (if other?
        first64
        fma64-selected)]
    [narrow-fn : (-> f32 f32 f32 f32)
      (if other?
        first32
        fma32-wildcard)]
    [wide : f64 (wide-fn 1.0000000009313226 1.0000000009313226 -1.0)]
    [narrow : f32
      (narrow-fn (cast 3.0 : f32) (cast 5.0 : f32) (cast -14.0 : f32))]
    ;; The product alone would round the last term of `wide` away.
    (if (and
      (= (f64-to-bits wide) 0x3e20000000200000)
      (= narrow (cast 1.0 : f32)))
      42
      1)))