;; A C call places its arguments by the callee's declared parameters: structs of
;; one word, of two and in memory, each before and among other integers and
;; floats, up to and past the last argument register, with and without a struct
;; result.
;; C side: benchmarks/c_abi_declared_args/baseline.c.
(defstruct Word
  (:repr c)
  (f f32)
  (i i32))

(defstruct Mixed
  (:repr c)
  (i i64)
  (f f64))

(defstruct Floats
  (:repr c)
  (a f64)
  (b f64))

(defstruct Big
  (:repr c)
  (a i64)
  (b f64)
  (c i64))

(defstruct Tail
  (:repr c)
  (d f64)
  (f f32))

(unsafe
  (extern (after [s : Big] [a : i64] [b : i64] [c : f64] [d : f32] [e : i64]) : i64 (:symbol "tl_cabi_declared_after")))

(unsafe
  (extern (between
    [a : i64]
    [s : Big]
    [b : i64]
    [t : Big]
    [c : i64]
    [d : i64]
    [e : i64]
    [f : i64]
    [g : i64]
    [h : f32]) : i64 (:symbol "tl_cabi_declared_between")))

(unsafe
  (extern (last
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]
    [x : Mixed]
    [f : f32]
    [g : i64]
    [y : Word]) : i64 (:symbol "tl_cabi_declared_last")))

(unsafe
  (extern (floats
    [a : f64]
    [b : f32]
    [c : f64]
    [d : f32]
    [e : f64]
    [f : f32]
    [g : f64]
    [x : Floats]
    [h : f32]
    [i : f64]
    [y : Word]) : i64 (:symbol "tl_cabi_declared_floats")))

(unsafe
  (extern (narrow
    [a : u8]
    [s : Big]
    [b : i8]
    [x : Mixed]
    [c : u16]
    [d : i16]
    [e : bool]
    [f : i8]
    [g : u8]
    [h : i16]) : i64 (:symbol "tl_cabi_declared_narrow")))

(unsafe
  (extern (stored
    [a : i64]
    [s : Big]
    [b : i64]
    [c : i64]
    [d : i64]
    [x : Mixed]
    [e : f32]
    [f : u8]
    [g : i64]) : Big (:symbol "tl_cabi_declared_stored")))

(unsafe
  (extern stored-pointer (:symbol "tl_cabi_declared_stored_ptr") : (CFunc
    non-null
    (-> i64 Big i64 i64 i64 Mixed f32 u8 i64 Big))))

(unsafe
  (extern (full
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]
    [x : Mixed]
    [f : f32]
    [g : i64]) : Big (:symbol "tl_cabi_declared_full")))

(unsafe
  (extern (pair [s : Big] [x : Mixed] [a : i64] [b : i16] [c : f32]) : Mixed (:symbol "tl_cabi_declared_pair")))

(unsafe
  (extern (variadic [s : Big] [f : f32] [x : Mixed] ...) : i64 (:symbol "tl_cabi_declared_variadic")))

(unsafe
  (extern (variadic-stored [s : Big] [count : i64] ...) : Big (:symbol "tl_cabi_declared_variadic_stored")))

(unsafe
  (extern (variadic-stored-floats [a : f64] [x : Floats] ...) : Big (:symbol "tl_cabi_declared_variadic_stored_floats")))

(unsafe
  (extern (tail [x : Tail] [a : i64]) : i64 (:symbol "tl_cabi_declared_tail")))

;; The wrappers are cold so that their arguments are not constants.
(define (call-after [e : i64] [d : f32] [c : f64] [b : i64] [a : i64] [s : Big])
  (:cold) : i64
  (unsafe
    (after s a b c d e)))

(define (call-between
  [h : f32]
  [t : Big]
  [s : Big]
  [g : i64]
  [f : i64]
  [a : i64])
  (:cold) : i64
  (unsafe
    (between a s 5 t 9 1 2 f g h)))

(define (call-last [y : Word] [g : i64] [x : Mixed] [e : i64] [a : i64])
  (:cold) : i64
  (unsafe
    (last a 2 3 4 e x (cast 8.0 : f32) g y)))

(define (call-floats [y : Word] [i : f64] [h : f32] [x : Floats] [b : f32])
  (:cold) : i64
  (unsafe
    (floats 1.0 b 3.0 (cast 4.0 : f32) 5.0 (cast 6.0 : f32) 7.0 x h i y)))

(define (call-narrow
  [h : i16]
  [g : u8]
  [f : i8]
  [e : bool]
  [d : i16]
  [c : u16]
  [x : Mixed]
  [b : i8]
  [s : Big]
  [a : u8])
  (:cold) : i64
  (unsafe
    (narrow a s b x c d e f g h)))

(define (call-narrow-constants [x : Mixed] [s : Big])
  (:cold) : i64
  (unsafe
    (narrow
      (cast 251 : u8)
      s
      (cast -123 : i8)
      x
      (cast 65535 : u16)
      (cast -32759 : i16)
      true
      (cast -126 : i8)
      (cast 253 : u8)
      (cast -32764 : i16))))

(define (digits [r : Big] [scale : i64] [last-scale : i64]) : i64
  (+ (* (+ (* r.a scale) (cast r.b : i64)) last-scale) r.c))

(define (call-stored
  [g : i64]
  [f : u8]
  [e : f32]
  [x : Mixed]
  [s : Big]
  [a : i64])
  (:cold) : i64
  (digits
    (unsafe
      (stored a s 5 6 7 x e f g))
    1000
    100000))

(define (call-stored-pointer
  [g : i64]
  [f : u8]
  [e : f32]
  [x : Mixed]
  [s : Big]
  [a : i64])
  (:cold) : i64
  (digits
    ((unsafe
        stored-pointer)
      a
      s
      5
      6
      7
      x
      e
      f
      g)
    1000
    100000))

(define (call-full [g : i64] [x : Mixed] [e : i64] [a : i64])
  (:cold) : i64
  (digits
    (unsafe
      (full a 2 3 4 e x (cast 8.0 : f32) g))
    100
    10000))

(define (call-pair [c : f32] [b : i16] [a : i64] [x : Mixed] [s : Big])
  (:cold) : i64
  (let
    [r : Mixed
      (unsafe
        (pair s x a b c))]
    (+ (* r.i 100000) (cast r.f : i64))))

(define (call-variadic
  [k : i8]
  [y : Mixed]
  [d : f32]
  [t : Big]
  [x : Mixed]
  [s : Big])
  (:cold) : i64
  (unsafe
    (variadic s (cast 4.0 : f32) x 7 8 9 t d y k)))

(define (call-variadic-fixed [x : Mixed] [s : Big])
  (:cold) : i64
  (unsafe
    (variadic s (cast 4.0 : f32) x)))

(define (call-variadic-stored [u : Big] [t : Big] [s : Big])
  (:cold) : i64
  (digits
    (unsafe
      (variadic-stored s 2 t u))
    1000000
    10))

;; Returns the call's own result, so the call writes to the caller's result.
(define (forward-variadic-stored [n : i64] [u : Big] [t : Big] [s : Big])
  (:cold) : Big
  (unsafe
    (variadic-stored s n t u)))

(define (forward-variadic-stored-floats [n : i64] [x : Floats] [a : f64])
  (:cold) : Big
  (unsafe
    (variadic-stored-floats a x n)))

;; The struct is built where it is passed: its last word is an `f32`.
(define (call-tail [f : f32] [a : i64] [d : f64])
  (:cold) : i64
  (unsafe
    (tail (Tail d f) a)))

(define (call-tail-stored [a : i64] [x : Tail])
  (:cold) : i64
  (unsafe
    (tail x a)))

(define (main) : i64
  (cond
    [(!= (call-after 8 (cast 7.0 : f32) 6.0 5 4 (Big 1 2.0 3)) 12345678) 1]
    [(!=
        (call-between (cast 5.0 : f32) (Big 6 7.0 8) (Big 2 3.0 4) 4 3 1)
        12345678912345)
      2]
    [(!= (call-last (Word (cast 1.0 : f32) 2) 9 (Mixed 6 7.0) 5 1) 12345678912)
      3]
    [(!=
        (call-floats
          (Word (cast 3.0 : f32) 4)
          2.0
          (cast 1.0 : f32)
          (Floats 8.0 9.0)
          (cast 2.0 : f32))
        1234567891234)
      4]
    [(!=
        (call-narrow
          (cast -32764 : i16)
          (cast 253 : u8)
          (cast -126 : i8)
          true
          (cast -32759 : i16)
          (cast 65535 : u16)
          (Mixed 6 7.0)
          (cast -123 : i8)
          (Big 2 3.0 4)
          (cast 251 : u8))
        1234567891234)
      5]
    [(!= (call-narrow-constants (Mixed 6 7.0) (Big 2 3.0 4)) 1234567891234) 6]
    [(!=
        (call-stored
          3
          (cast 252 : u8)
          (cast 1.0 : f32)
          (Mixed 8 9.0)
          (Big 2 3.0 4)
          1)
        123456789123)
      7]
    [(!=
        (call-stored-pointer
          3
          (cast 252 : u8)
          (cast 1.0 : f32)
          (Mixed 8 9.0)
          (Big 2 3.0 4)
          1)
        123456789123)
      8]
    [(!= (call-full 9 (Mixed 6 7.0) 5 1) 123456789) 9]
    [(!=
        (call-pair
          (cast 8.0 : f32)
          (cast -32761 : i16)
          6
          (Mixed 4 5.0)
          (Big 1 2.0 3))
        12345678)
      10]
    [(!=
        (call-variadic
          (cast -122 : i8)
          (Mixed 4 5.0)
          (cast 3.0 : f32)
          (Big 0 1.0 2)
          (Mixed 5 6.0)
          (Big 1 2.0 3))
        1234567890123456)
      11]
    [(!= (call-variadic-fixed (Mixed 5 6.0) (Big 0 2.0 3)) 23456) 12]
    [(!=
        (call-variadic-stored (Big 7 8.0 9) (Big 4 5.0 6) (Big 1 2.0 3))
        1234567892)
      13]
    [(!=
        (digits
          (forward-variadic-stored 2 (Big 7 8.0 9) (Big 4 5.0 6) (Big 1 2.0 3))
          1000000
          10)
        1234567892)
      14]
    [(!=
        (digits
          (forward-variadic-stored-floats 4 (Floats 2.0 3.0) 1.0)
          1
          10)
        1234)
      15]
    [(!= (call-tail (cast 2.0 : f32) 3 1.0) 123) 16]
    [(!= (call-tail-stored 3 (Tail 1.0 (cast 2.0 : f32))) 123) 17]
    [(!=
        (unsafe
          (tail (Tail 1.0 (cast 2.0 : f32)) 3))
        123)
      18]
    [else 42]))