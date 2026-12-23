;; Negative-control fixture for MIR fallback detection.
;; - `lane-control` reads its lane index in scalar mode. Typed MIR has no lane
;;   identity there, so it takes the text backend (`precheck:instr-shape`) at
;;   -O0 and -O2 on both Linux ELF64 and Windows COFF64.
;; - `call-fallback-control` performs a call and lowers via MIR at -O0 and -O2.
(define (lane-control [n : i64])
  (:cold) : i64
  (spmd-reduce sum ([i : i64 0 n]) 0 (+ (program-count) (program-index))))

(define (call-fallback-control [x : i64])
  (:cold) : i64
  (+ (lane-control x) 11))

(define (main) : i64
  (begin
    (call-fallback-control 5)
    0))