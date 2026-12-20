;; Negative-control fixture for MIR fallback detection.
;; - Calling stdlib.runtime.atomic-i64-load-ptr emits the structural inline
;;   memory runtime helper `tl_atomic_i64_load_ptr`, which triggers
;;   `precheck:sym-runtime` at -O2 on both Linux ELF64 and Windows COFF64.
;; - `call-fallback-control` performs a call, triggering `precheck:instr-shape`
;;   at unframed -O0 while lowering via MIR at -O2.
(import stdlib.runtime)

(define (atomic-load-control [seed : i64]) : i64
  (let
    [word : i64 (+ (* seed 3) 7)]
    (unsafe
      (let
        [p : (Ptr i64) (ptr-cast (ptr-addr-of word) : (Ptr i64))]
        (runtime.atomic-i64-load-ptr p)))))

(define (call-fallback-control [x : i64]) : i64
  (+ (atomic-load-control x) 11))

(define (main) : i64
  (- (call-fallback-control 5) 33))