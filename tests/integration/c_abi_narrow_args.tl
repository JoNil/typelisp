;; A C call extends an 8- or 16-bit integer argument to 32 bits by the signedness
;; of its type, and C's `char` is signed (#11805). Every value below is cut from
;; a wider one, so the bits above it are set unless the call clears them. The
;; callees read whole 32-bit registers.
(extern (identity [x : i64]) : i64 (:symbol "tl_cabi_narrow_identity"))
(extern (take-u8 [x : u8]) : i64 (:symbol "tl_cabi_narrow_u8"))
(extern (take-i8 [x : i8]) : i64 (:symbol "tl_cabi_narrow_i8"))
(extern (take-u16 [x : u16]) : i64 (:symbol "tl_cabi_narrow_u16"))
(extern (take-i16 [x : i16]) : i64 (:symbol "tl_cabi_narrow_i16"))
(extern (take-char [x : char]) : i64 (:symbol "tl_cabi_narrow_char"))
(extern u8-pointer (:symbol "tl_cabi_narrow_u8_pointer") : (CFunc
  non-null
  (-> u8 i64)))
(extern i16-pointer (:symbol "tl_cabi_narrow_i16_pointer") : (CFunc
  non-null
  (-> i16 i64)))
(extern (mixed
  [a : i64]
  [b : u8]
  [c : i16]
  [d : f64]
  [e : i8]
  [f : u16]
  [g : bool]
  [h : char]
  [i : u8]
  [j : i16]) : i64 (:symbol "tl_cabi_narrow_mixed"))
(extern (variadic [r : i64] ...) : i64 (:symbol "tl_cabi_narrow_variadic"))

;; C leaves the bits above a narrow result undefined; here they are set.
(extern (give-u8 [x : i64]) : u8 (:symbol "tl_cabi_narrow_identity"))
(extern (give-i16 [x : i64]) : i16 (:symbol "tl_cabi_narrow_identity"))
(extern (give-bool [x : i64]) : bool (:symbol "tl_cabi_narrow_identity"))

(define global-value : (-> u8 i64)
  take-u8)
(define failures : i64
  0)

(define (check [got : i64] [want : i64])
  (:cold) : unit
  (when (!= got want) (set! failures (+ failures 1))))

(define (apply-u8 [f : (-> u8 i64)] [x : i64])
  (:cold) : i64
  (f (cast x : u8)))

(define (apply-i16 [f : (-> i16 i64)] [x : i64])
  (:cold) : i64
  (f (cast x : i16)))

(define (call-tail [x : u8])
  (:cold) : i64
  (take-u8 x))

(define (call-constants)
  (:cold) : i64
  (+ (* 1000 (take-u8 (cast 456 : u8))) (take-i8 (cast -3 : i8))))

(define (call-loaded [bytes : (& (Array u8 2))])
  (:cold) : i64
  (+ 1 (take-u8 (array-ref bytes 1))))

(define (call-mixed [x : i64])
  (:cold) : i64
  (mixed
    1
    (cast x : u8)
    (cast x : i16)
    5.0
    (cast x : i8)
    (cast x : u16)
    (= x 0)
    (cast x : char)
    (cast x : u8)
    (cast x : i16)))

(define (call-variadic [x : i64])
  (:cold) : i64
  (variadic
    1
    (cast x : u8)
    (cast x : i16)
    (cast x : i8)
    (cast x : u16)
    (= x 0)
    (cast x : u8)
    (cast x : i16)))

(define (main) : i64
  (let
    [x : i64 (identity 0x7bcdef0f298)]
    [bytes : (Array u8 2) (array (cast x : u8) (cast (+ x 1) : u8))]
    (check (take-u8 (cast x : u8)) 152)
    (check (take-i8 (cast x : i8)) -104)
    (check (take-u16 (cast x : u16)) 62104)
    (check (take-i16 (cast x : i16)) -3432)
    (check (take-char (cast x : char)) -104)
    (check (take-u8 (+ (cast x : u8) (cast 200 : u8))) 96)
    (check (u8-pointer (cast x : u8)) 152)
    (check (i16-pointer (cast x : i16)) -3432)
    (check (apply-u8 take-u8 x) 152)
    (check (apply-u8 global-value x) 152)
    (check (apply-i16 take-i16 x) -3432)
    (check (call-tail (cast x : u8)) 152)
    (check (call-constants) 199997)
    (check (call-loaded (& bytes)) 154)
    (check (call-mixed x) 61714582558972)
    (check (call-variadic x) 65912022751)
    (check (cast (give-u8 x) : i64) 152)
    (check (cast (give-i16 x) : i64) -3432)
    (check
      (if (give-bool (- x 0x98))
        1
        0)
      0)
    (if (= failures 0)
      42
      1)))