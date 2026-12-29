;; A C function may leave the bits above a narrow result undefined (#11657). The
;; C provider (`cabi_value_dirty*`) sets them in every result. A bool is read from
;; its whole register, so every call that hands one on to TypeLisp code must extend
;; it: the closure entry of a scalar extern, the wrapper of an extern with an
;; aggregate parameter, and a function that returns the C call's result directly.
;; A narrow integer is not extended: its cases hold because every reader uses the
;; type's own width (#11717).
(defstruct Triple
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(unsafe
  (extern (equal [a : i64] [b : i64]) : bool (:symbol "cabi_value_dirty_equal")))

(unsafe
  (extern (varargs-equal [a : i64] [b : i64] ...) : bool (:symbol "cabi_value_dirty_varargs_equal")))

(unsafe
  (extern (triple-equal [t : Triple] [b : i64]) : bool (:symbol "cabi_value_dirty_triple_equal")))

(unsafe
  (extern (scale-i8 [a : i64]) : i8 (:symbol "cabi_value_dirty")))

(unsafe
  (extern (triple-i8 [t : Triple]) : i8 (:symbol "cabi_value_dirty_triple")))

(unsafe
  (extern (scale-i16 [a : i64]) : i16 (:symbol "cabi_value_dirty")))

(unsafe
  (extern (triple-i16 [t : Triple]) : i16 (:symbol "cabi_value_dirty_triple")))

(unsafe
  (extern (scale-i32 [a : i64]) : i32 (:symbol "cabi_value_dirty")))

(unsafe
  (extern (varargs-i32 [a : i64] ...) : i32 (:symbol "cabi_value_dirty_varargs")))

(unsafe
  (extern (triple-i32 [t : Triple]) : i32 (:symbol "cabi_value_dirty_triple")))

(unsafe
  (extern (scale-u8 [a : i64]) : u8 (:symbol "cabi_value_dirty")))

(unsafe
  (extern (triple-u8 [t : Triple]) : u8 (:symbol "cabi_value_dirty_triple")))

(unsafe
  (extern (scale-u16 [a : i64]) : u16 (:symbol "cabi_value_dirty")))

(unsafe
  (extern (triple-u16 [t : Triple]) : u16 (:symbol "cabi_value_dirty_triple")))

(unsafe
  (extern (scale-u32 [a : i64]) : u32 (:symbol "cabi_value_dirty")))

(unsafe
  (extern (triple-u32 [t : Triple]) : u32 (:symbol "cabi_value_dirty_triple")))

(define (call-equal [f : (-> i64 i64 bool)] [a : i64])
  (:cold) : i64
  (if (f a 2)
    1
    0))

(define (call-triple-equal [f : (-> Triple i64 bool)] [a : i64])
  (:cold) : i64
  (if (f (Triple a 0 0) 2)
    1
    0))

(define (return-equal [a : i64] [b : i64])
  (:cold) : bool
  (unsafe
    (equal a b)))

(define (return-varargs-equal [a : i64] [b : i64])
  (:cold) : bool
  (unsafe
    (varargs-equal a b 1.5)))

(define (return-triple-equal [t : Triple] [b : i64])
  (:cold) : bool
  (unsafe
    (triple-equal t b)))

(define (return-i32 [a : i64])
  (:cold) : i32
  (unsafe
    (scale-i32 a)))

(define (return-varargs-i32 [a : i64])
  (:cold) : i32
  (unsafe
    (varargs-i32 a 1.5)))

(define (call-i8 [f : (-> i64 i8)] [a : i64])
  (:cold) : f64
  (cast (f a) : f64))

(define (call-triple-i8 [f : (-> Triple i8)] [a : i64])
  (:cold) : f64
  (cast (f (Triple a 0 0)) : f64))

(define (call-i16 [f : (-> i64 i16)] [a : i64])
  (:cold) : f64
  (cast (f a) : f64))

(define (call-triple-i16 [f : (-> Triple i16)] [a : i64])
  (:cold) : f64
  (cast (f (Triple a 0 0)) : f64))

(define (call-i32 [f : (-> i64 i32)] [a : i64])
  (:cold) : f64
  (cast (f a) : f64))

(define (call-triple-i32 [f : (-> Triple i32)] [a : i64])
  (:cold) : f64
  (cast (f (Triple a 0 0)) : f64))

(define (call-u8 [f : (-> i64 u8)] [a : i64])
  (:cold) : f64
  (cast (f a) : f64))

(define (call-triple-u8 [f : (-> Triple u8)] [a : i64])
  (:cold) : f64
  (cast (f (Triple a 0 0)) : f64))

(define (call-u16 [f : (-> i64 u16)] [a : i64])
  (:cold) : f64
  (cast (f a) : f64))

(define (call-triple-u16 [f : (-> Triple u16)] [a : i64])
  (:cold) : f64
  (cast (f (Triple a 0 0)) : f64))

(define (call-u32 [f : (-> i64 u32)] [a : i64])
  (:cold) : f64
  (cast (f a) : f64))

(define (call-triple-u32 [f : (-> Triple u32)] [a : i64])
  (:cold) : f64
  (cast (f (Triple a 0 0)) : f64))

(define (main) : i64
  (cond
    [(!=
        (call-equal
          (unsafe
            equal)
          4096)
        0)
      1]
    [(!=
        (call-equal
          (unsafe
            equal)
          2)
        1)
      2]
    [(!=
        (call-triple-equal
          (unsafe
            triple-equal)
          4096)
        0)
      3]
    [(!=
        (call-triple-equal
          (unsafe
            triple-equal)
          2)
        1)
      4]
    [(return-equal 4096 2) 5]
    [(not (return-equal 2 2)) 6]
    [(return-triple-equal (Triple 4096 0 0) 2) 7]
    [(not (return-triple-equal (Triple 2 0 0) 2)) 8]
    [(!=
        (call-i8
          (unsafe
            scale-i8)
          100)
        44.0)
      9]
    [(!=
        (call-triple-i8
          (unsafe
            triple-i8)
          100)
        44.0)
      10]
    [(!=
        (call-i16
          (unsafe
            scale-i16)
          30000)
        24464.0)
      11]
    [(!=
        (call-triple-i16
          (unsafe
            triple-i16)
          30000)
        24464.0)
      12]
    [(!=
        (call-i32
          (unsafe
            scale-i32)
          2000000000)
        1705032704.0)
      13]
    [(!=
        (call-triple-i32
          (unsafe
            triple-i32)
          2000000000)
        1705032704.0)
      14]
    [(!=
        (call-u8
          (unsafe
            scale-u8)
          100)
        44.0)
      15]
    [(!=
        (call-triple-u8
          (unsafe
            triple-u8)
          100)
        44.0)
      16]
    [(!=
        (call-u16
          (unsafe
            scale-u16)
          30000)
        24464.0)
      17]
    [(!=
        (call-triple-u16
          (unsafe
            triple-u16)
          30000)
        24464.0)
      18]
    [(!=
        (call-u32
          (unsafe
            scale-u32)
          2000000000)
        1705032704.0)
      19]
    [(!=
        (call-triple-u32
          (unsafe
            triple-u32)
          2000000000)
        1705032704.0)
      20]
    [(!= (call-i32 return-i32 2000000000) 1705032704.0) 21]
    [(!= (call-i32 return-varargs-i32 2000000000) 1705032704.0) 22]
    [(return-varargs-equal 4096 2) 23]
    [(not (return-varargs-equal 2 2)) 24]
    [else 42]))