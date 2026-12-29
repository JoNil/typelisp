;; #11727: System V passes a struct of two words wholly in registers or wholly on
;; the stack, and a later argument may still take a register that the struct left.
;; Win64 passes the address of a copy.
;; C side: benchmarks/c_abi_two_word_struct_args/baseline.c.
(defstruct Ints
  (:repr c)
  (a i64)
  (b i64))

(defstruct IntFloat
  (:repr c)
  (i i64)
  (f f64))

(defstruct FloatInt
  (:repr c)
  (f f64)
  (i i64))

(defstruct Floats
  (:repr c)
  (a f64)
  (b f64))

(defstruct Words12
  (:repr c)
  (a i32)
  (b i32)
  (c i32))

(defstruct Floats12
  (:repr c)
  (a f32)
  (b f32)
  (c f32))

(defstruct Words24
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(unsafe
  (extern (two-ints
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]
    [p : Ints]
    [f : i64]) : i64 (:symbol "tl_cabi_two_ints")))

(unsafe
  (extern two-ints-ptr (:symbol "tl_cabi_two_ints_ptr") : (CFunc
    non-null
    (-> i64 i64 i64 i64 i64 Ints i64 i64))))

(unsafe
  (extern (two-mixed
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]
    [f : i64]
    [x : IntFloat]
    [g : f64]) : i64 (:symbol "tl_cabi_two_mixed")))

(unsafe
  (extern (two-floats
    [a : f64]
    [b : f64]
    [c : f64]
    [d : f64]
    [e : f64]
    [f : f64]
    [g : f64]
    [x : Floats]
    [h : f64]
    [y : FloatInt]
    [i : i64]) : i64 (:symbol "tl_cabi_two_floats")))

(unsafe
  (extern (two-several
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]
    [x : Words12]
    [f : f64]
    [y : Ints]
    [g : i64]
    [z : Floats12]
    [h : i64]) : i64 (:symbol "tl_cabi_two_several")))

(unsafe
  (extern (two-sret
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [x : Ints]
    [e : i64]
    [y : IntFloat]) : Words24 (:symbol "tl_cabi_two_sret")))

(unsafe
  (extern (two-pair
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]
    [x : Words12]
    [y : Words24]
    [f : i64]
    [z : Ints]) : Ints (:symbol "tl_cabi_two_pair")))

(unsafe
  (extern two-pair-ptr (:symbol "tl_cabi_two_pair_ptr") : (CFunc
    non-null
    (-> i64 i64 i64 i64 i64 Words12 Words24 i64 Ints Ints))))

(unsafe
  (extern (two-globals
    [a : f32]
    [b : f64]
    [c : f32]
    [d : f64]
    [e : f32]
    [f : f64]
    [g : f32]
    [x : Floats12]
    [h : f64]
    [i : i64]) : i64 (:symbol "tl_cabi_two_globals")))

(unsafe
  (extern (two-string-mixed
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [s : String]
    [x : IntFloat]) : i64 (:symbol "tl_cabi_two_string_mixed")))

(unsafe
  (extern (two-string-ints
    [a : i64]
    [b : i64]
    [c : i64]
    [s : String]
    [x : Ints]
    [f : i64]) : i64 (:symbol "tl_cabi_two_string_ints")))

(unsafe
  (extern (two-variadic [ints : i64] ...) : i64 (:symbol "tl_cabi_two_variadic")))

(unsafe
  (extern (two-callback
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]
    [x : Ints]
    [y : IntFloat]
    [f : i64]) : i64 (:symbol "tl_cabi_two_callback")))

;; The wrappers are cold so that their arguments are their own parameters.
(define (call-ints [f : i64] [p : Ints] [a : i64])
  (:cold) : i64
  (unsafe
    (two-ints a 2 3 4 5 p f)))

(define (call-pointer [f : i64] [p : Ints] [a : i64])
  (:cold) : i64
  ((unsafe
      two-ints-ptr)
    a
    2
    3
    4
    5
    p
    f))

(define (call-mixed [g : f64] [x : IntFloat] [f : i64] [a : i64])
  (:cold) : i64
  (unsafe
    (two-mixed a 2 3 4 5 f x g)))

(define (call-floats [i : i64] [y : FloatInt] [h : f64] [x : Floats] [a : f64])
  (:cold) : i64
  (unsafe
    (two-floats a 2.0 3.0 4.0 5.0 6.0 7.0 x h y i)))

(define (call-several
  [h : i64]
  [z : Floats12]
  [g : i64]
  [y : Ints]
  [f : f64]
  [x : Words12])
  (:cold) : i64
  (unsafe
    (two-several 1 2 3 4 5 x f y g z h)))

(define (call-sret [y : IntFloat] [e : i64] [x : Ints] [a : i64])
  (:cold) : i64
  (let
    [r : Words24
      (unsafe
        (two-sret a 2 3 4 x e y))]
    (+ (* (+ (* r.a 1000) r.b) 100) r.c)))

(define (call-pair [z : Ints] [f : i64] [y : Words24] [x : Words12] [a : i64])
  (:cold) : i64
  (let
    [r : Ints
      (unsafe
        (two-pair a 2 3 4 5 x y f z))]
    (+ (* r.a 1000000) r.b)))

(define (call-pair-pointer
  [z : Ints]
  [f : i64]
  [y : Words24]
  [x : Words12]
  [a : i64])
  (:cold) : i64
  (let
    [r : Ints
      ((unsafe
          two-pair-ptr)
        a
        2
        3
        4
        5
        x
        y
        f
        z)]
    (+ (* r.a 1000000) r.b)))

;; A global or literal takes the register that its type says.
(define global-f32 : f32
  (cast 1.0 : f32))
(define global-f64 : f64
  2.0)
(define global-i64 : i64
  2)

(define (call-globals [h : f64] [x : Floats12] [g : f32])
  (:cold) : i64
  (let
    [c : f32 (cast 3.0 : f32)]
    [e : f32 (cast 5.0 : f32)]
    (unsafe
      (two-globals global-f32 global-f64 c 4.0 e 6.0 g x h global-i64))))

;; A string is not a struct, but it takes two registers too.
(define (call-string-mixed [x : IntFloat] [s : String] [a : i64])
  (:cold) : i64
  (unsafe
    (two-string-mixed a 2 3 4 s x)))

(define (call-string-ints [f : i64] [x : Ints] [s : String] [a : i64])
  (:cold) : i64
  (unsafe
    (two-string-ints a 2 3 s x f)))

;; The first call has a register left for both words of `y`, the second has not.
(define (call-variadic-fits [g : f64] [y : IntFloat] [x : Floats])
  (:cold) : i64
  (unsafe
    (two-variadic 1 x 3 y g)))

(define (call-variadic-stack [g : f64] [y : IntFloat] [x : Floats])
  (:cold) : i64
  (unsafe
    (two-variadic 5 x 3 4 5 6 7 y g)))

(define (exported
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [x : Ints]
  [y : IntFloat]
  [f : i64])
  (:export-symbol "tl_cabi_two_exported") : i64
  (+
    (*
      10
      (let
        [f-arg : i64 x.a]
        [x-arg (IntFloat x.b (cast y.i : f64))]
        (unsafe
          (two-mixed a b c d e f-arg x-arg y.f))))
    f))

(define (call-callback [f : i64] [y : IntFloat] [x : Ints] [a : i64])
  (:cold) : i64
  (unsafe
    (two-callback a 2 3 4 5 x y f)))

(define (main) : i64
  (cond
    [(!= (call-ints 8 (Ints 6 7) 1) 123456780) 1]
    [(!= (call-pointer 8 (Ints 6 7) 1) 123456780) 2]
    [(!= (call-mixed 9.0 (IntFloat 7 8.0) 6 1) 123456789) 3]
    [(!=
        (call-floats 4 (FloatInt 2.0 3) 1.0 (Floats 8.0 9.0) 1.0)
        1234567891234)
      4]
    [(!=
        (call-several 7 (Floats12 4.0 5.0 6.0) 3 (Ints 1 2) 9.0 (Words12 6 7 8))
        1234567891234567)
      5]
    [(!= (call-sret (IntFloat 8 9.0) 7 (Ints 5 6) 1) 123456789) 6]
    [(!=
        (call-pair (Ints 4 5) 3 (Words24 9 1 2) (Words12 6 7 8) 1)
        12345678912345)
      7]
    [(!= (call-variadic-fits 6.0 (IntFloat 4 5.0) (Floats 1.0 2.0)) 123456) 8]
    [(!= (call-variadic-stack 1.0 (IntFloat 8 9.0) (Floats 1.0 2.0)) 1234567891)
      9]
    [(!= (call-callback 3 (IntFloat 8 9.0) (Ints 6 7) 1) 5432176983) 10]
    [(!=
        (call-pair-pointer (Ints 4 5) 3 (Words24 9 1 2) (Words12 6 7 8) 1)
        12345678912345)
      11]
    [(!=
        (call-globals 1.0 (Floats12 8.0 9.0 0.0) (cast 7.0 : f32))
        123456789012)
      12]
    [(!= (call-string-mixed (IntFloat 6 7.0) "hello" 1) 12345671) 13]
    [(!= (call-string-ints 7 (Ints 5 6) "four" 1) 12345671) 14]
    [else 42]))