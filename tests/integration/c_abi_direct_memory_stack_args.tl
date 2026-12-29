;; A direct C call with several structs passed by value on the stack. Its stack
;; arguments were sized from the variable numbering before slot sharing: too
;; little room, so they overwrote the caller's floats (#11736).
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

(define (call
  [x2 : f64]
  [a2 : f64]
  [x4 : f64]
  [y1 : i64]
  [a6 : W24]
  [a0 : f32]
  [x0 : f64]
  [a3 : u8]
  [a1 : W32]
  [y2 : i64]
  [a5 : W24]
  [a4 : u8]
  [x3 : f64]
  [x1 : f64]
  [y0 : i64])
  (:cold) : i64
  (let
    [w0 : f64 (+ x0 0.5)]
    [q : W24
      (unsafe
        (check a0 a1 a2 a3 a4 a5 a6))]
    (cond
      [(!= q.m0 0) q.m0]
      [(!= (+ (+ (+ (+ (+ x0 x1) x2) x3) x4) a2) -202.0) 98]
      [(!= (+ (+ y0 y1) y2) 6000) 97]
      [(!= w0 10.5) 96]
      [else 0])))

(define (main) : i64
  (call
    30.0
    -352.0
    50.0
    2000
    (W24 4 5 6)
    (cast -851.0 : f32)
    10.0
    (cast 102 : u8)
    (W32 977.0 8 9 -27.0)
    3000
    (W24 1 2 3)
    (cast 133 : u8)
    40.0
    20.0
    1000))