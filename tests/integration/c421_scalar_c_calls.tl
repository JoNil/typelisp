;; Direct, indirect and variadic C calls: float literals of both widths, more
;; floats than there are registers for, and narrow integers in registers and on
;; the stack. C side: benchmarks/c421_scalar_c_calls/baseline.c.
(unsafe
  (extern (floats [a : f32] [b : f64] [c : i32] [d : f32]) : i32 (:symbol "tl_c421_floats")))

(unsafe
  (extern floats-ptr (:symbol "tl_c421_floats_ptr") : (CFunc
    non-null
    (-> f32 f64 i32 f32 i32))))

(unsafe
  (extern (variadic [n : i32] ...) : i32 (:symbol "tl_c421_variadic")))

(unsafe
  (extern (narrow
    [a : i8]
    [b : u8]
    [c : i16]
    [d : u16]
    [e : i32]
    [f : u32]
    [g : i8]
    [h : u8]
    [i : i16]) : i32 (:symbol "tl_c421_narrow")))

(unsafe
  (extern narrow-ptr (:symbol "tl_c421_narrow_ptr") : (CFunc
    non-null
    (-> i8 u8 i16 u16 i32 u32 i8 u8 i16 i32))))

(define (call-floats [x : i32])
  (:cold) : i32
  (+
    (*
      2
      (unsafe
        (floats 1.5 2.5 x 4.25)))
    ((unsafe
        floats-ptr)
      1.5
      2.5
      x
      4.25)))

(define (call-narrow [x : i64])
  (:cold) : i32
  (+
    (let
      [i : i16 (cast x : i16)]
      (unsafe
        (narrow -1 200 -300 60000 -70000 4000000000 -128 255 i)))
    (*
      2
      ((unsafe
          narrow-ptr)
        -1
        200
        -300
        60000
        -70000
        4000000000
        (cast x : i8)
        (cast x : u8)
        (cast x : i16)))))

(define (call-variadic [x : i64] [g : f64])
  (:cold) : i32
  (+
    (unsafe
      (variadic 6 1 1.5 x g 3 2.5))
    (unsafe
      (variadic 18 x g x g x g x g x g x g x g x g x g))
    (unsafe
      (variadic 1 -7))
    (unsafe
      (variadic 0))))

(define (main) : i64
  (cond
    ;; 150 + 25 - 3 + 4250, three times
    [(!= (call-floats -3) 13266) 1]
    [(!= (call-narrow 1234567) -1161115) 2]
    [(!= (call-variadic 1 0.25) 193711021) 3]
    [else 42]))