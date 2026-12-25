;; Negative-control fixture for MIR fallback detection.
;; - `bits-control` reads `f64` lanes as integer bits in its `foreach`, which typed
;;   MIR does not take yet, so it takes the text backend (`lower:scan-fail`) at -O0
;;   and -O2 on both Linux ELF64 and Windows COFF64.
;; - `call-fallback-control` performs a call and lowers via MIR at -O0 and -O2.
(import stdlib.math)

(define (bits-control
  [xs : (& (Slice f64))]
  [out : (&mut (Slice u64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (math.f64-to-bits (array-ref xs i)))))

(define (call-fallback-control [x : i64])
  (:cold) : i64
  (let
    [xs : (Array f64 8) (make-array f64 8)]
    [out : (Array u64 8) (make-array u64 8)]
    (bits-control (& xs) (&mut out) x)
    (+ (cast (array-ref out 0) : i64) 11)))

(define (main) : i64
  (begin
    (call-fallback-control 5)
    0))