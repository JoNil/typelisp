;; The -O2 and -Os failure of the program in #11736: a struct parameter built
;; from constants in a cold caller went out as a pointer and a length.
;; C side: benchmarks/c_abi_direct_memory_stack_args/baseline.c.
(defstruct W24
  (:repr c)
  (m0 i64)
  (m1 i64)
  (m2 i64))

(defstruct W32
  (:repr c)
  (m0 f64)
  (m1 i64)
  (m2 i64)
  (m3 f64))

(unsafe
  (extern (check
    [a0 : f32]
    [a1 : W32]
    [a2 : f64]
    [a3 : u8]
    [a4 : u8]
    [a5 : W24]
    [a6 : W24]) : W24 (:symbol "tl_cabi_direct_memory")))

(define (call [a6 : W24] [a1 : W32] [a5 : W24])
  (:cold) : i64
  (let
    [q : W24
      (let
        [a0 : f32 (cast -851.0 : f32)]
        [a3 : u8 (cast 102 : u8)]
        [a4 : u8 (cast 133 : u8)]
        (unsafe
          (check a0 a1 -352.0 a3 a4 a5 a6)))]
    q.m0))

(define (run)
  (:cold) : i64
  (call (W24 4 5 6) (W32 977.0 8 9 -27.0) (W24 1 2 3)))

;; The first struct argument that arrived wrong, or 0.
(define (main) : i64
  (run))