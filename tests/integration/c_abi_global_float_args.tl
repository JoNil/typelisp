;; A global f32 or f64, or a global struct of one such word, passed to a call. Its
;; type decides which argument registers the other arguments take (#11767).
;; C side: benchmarks/c_abi_global_float_args/baseline.c.
(import stdlib.io)

(defstruct Words24
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(defstruct Floats16
  (:repr c)
  (a f64)
  (b f64))

(defstruct Mixed24
  (:repr c)
  (a f64)
  (b i64)
  (c f64))

(defstruct Float8
  (:repr c)
  (a f64))

(defstruct Pair8
  (:repr c)
  (a f32)
  (b f32))

(define global-f64 : f64
  9.0)
(define global-f32 : f32
  (cast 8.0 : f32))
(define global-i64 : i64
  7)
(define global-float8 : Float8
  (Float8 6.0))
(define global-pair8 : Pair8
  (Pair8 (cast 6.0 : f32) (cast 7.0 : f32)))

(unsafe
  (extern extern-f64 (:symbol "tl_cabi_extern_f64") : f64))

(unsafe
  (extern extern-float8 (:symbol "tl_cabi_extern_float8") : Float8))

(unsafe
  (extern extern-pair8 (:symbol "tl_cabi_extern_pair8") : Pair8))

(unsafe
  (extern (fold-f64 [a : i64] [b : i64] [c : f64]) : i64 (:symbol "tl_cabi_gf_f64")))

(unsafe
  (extern (fold-f32 [a : i64] [b : f32] [c : i64]) : i64 (:symbol "tl_cabi_gf_f32")))

(unsafe
  (extern (fold-mixed [a : i64] [b : i64] [c : i64] [d : f64] [e : f32]) : i64 (:symbol "tl_cabi_gf_mixed")))

(unsafe
  (extern (fold-stack
    [s : f64]
    [z : f64]
    [m : Mixed24]
    [a : f64]
    [b : f64]
    [d : Floats16]) : i64 (:symbol "tl_cabi_gf_stack")))

(unsafe
  (extern (fold-variadic [a : i64] ...) : i64 (:symbol "tl_cabi_gf_variadic")))

(unsafe
  (extern words-f64 (:symbol "tl_cabi_gf_words_f64") : (CFunc
    non-null
    (-> Words24 f64 i64))))

(unsafe
  (extern words-f32 (:symbol "tl_cabi_gf_words_f32") : (CFunc
    non-null
    (-> Words24 f32 i64))))

(unsafe
  (extern make-words (:symbol "tl_cabi_gf_make_words") : (CFunc
    non-null
    (-> f64 Words24))))

;; The integers swap registers, so each must be read before the other's write.
(define (swap-f64 [a : i64] [b : i64])
  (:cold) : i64
  (unsafe
    (fold-f64 b a global-f64)))

(define (swap-f32 [a : i64] [b : i64])
  (:cold) : i64
  (unsafe
    (fold-f32 b global-f32 a)))

(define (swap-extern [a : i64] [b : i64])
  (:cold) : i64
  (unsafe
    (fold-f64 b a extern-f64)))

(define (swap-mixed [a : i64] [b : i64])
  (:cold) : i64
  (unsafe
    (fold-mixed b global-i64 a global-f64 global-f32)))

(define (swap-variadic [a : i64] [b : i64])
  (:cold) : i64
  (unsafe
    (fold-variadic b a global-f64 global-i64)))

;; `d` follows the global in the floating-point registers.
(define (later-floats [s : f64] [z : f64] [d : Floats16])
  (:cold) : i64
  (let
    [m (Mixed24 3.0 0 0.0)]
    (unsafe
      (fold-stack s z m global-f64 4.0 d))))

;; `x` and `y` trade registers, and the struct and `b` come before them in the
;; floating-point registers.
(define (fold-digits [a : f64] [b : f64] [c : f64] [d : f64])
  (:cold) : i64
  (cast (+ (+ (* 1000.0 a) (* 100.0 b)) (+ (* 10.0 c) d)) : i64))

(define (fold-float8 [s : Float8] [b : f64] [c : f64] [d : f64])
  (:cold) : i64
  (fold-digits s.a b c d))

(define (fold-pair8 [s : Pair8] [b : f64] [c : f64] [d : f64])
  (:cold) : i64
  (+ (* 10000 (cast s.a : i64)) (fold-digits (cast s.b : f64) b c d)))

(define (float8-extern-global [x : f64] [y : f64])
  (:cold) : i64
  (fold-float8
    (unsafe
      extern-float8)
    global-f64
    y
    x))

(define (float8-extern-literal [x : f64] [y : f64])
  (:cold) : i64
  (fold-float8
    (unsafe
      extern-float8)
    9.0
    y
    x))

(define (float8-global [x : f64] [y : f64])
  (:cold) : i64
  (fold-float8 global-float8 global-f64 y x))

(define (pair8-extern-global [x : f64] [y : f64])
  (:cold) : i64
  (fold-pair8
    (unsafe
      extern-pair8)
    global-f64
    y
    x))

(define (pair8-extern-literal [x : f64] [y : f64])
  (:cold) : i64
  (fold-pair8
    (unsafe
      extern-pair8)
    9.0
    y
    x))

(define (pair8-global [x : f64] [y : f64])
  (:cold) : i64
  (fold-pair8 global-pair8 global-f64 y x))

;; A large struct makes the call's argument types come from the values passed.
(define (pointer-f64)
  (:cold) : i64
  ((unsafe
      words-f64)
    (Words24 1 2 3)
    global-f64))

(define (pointer-f32)
  (:cold) : i64
  ((unsafe
      words-f32)
    (Words24 1 2 3)
    global-f32))

(define (pointer-result)
  (:cold) : i64
  (let
    [w : Words24
      ((unsafe
          make-words)
        global-f64)]
    (+ (+ (* 10000 w.a) (* 100 w.b)) w.c)))

(define (main) : i64
  (io.print
    "{} {} {} {} {}\n"
    (swap-f64 1 2)
    (swap-f32 1 2)
    (swap-extern 1 2)
    (swap-mixed 1 2)
    (swap-variadic 1 2))
  (io.print
    "{} {} {} {}\n"
    (later-floats 1.0 2.0 (Floats16 5.0 6.0))
    (pointer-f64)
    (pointer-f32)
    (pointer-result))
  (io.print
    "{} {} {}\n"
    (float8-extern-global 2.0 3.0)
    (float8-extern-literal 2.0 3.0)
    (float8-global 2.0 3.0))
  (io.print
    "{} {} {}\n"
    (pair8-extern-global 2.0 3.0)
    (pair8-extern-literal 2.0 3.0)
    (pair8-global 2.0 3.0))
  0)