;; A global f32 or f64 passed to a C function. Its type decides which argument
;; registers the other arguments take (#11767).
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

(define global-f64 : f64
  9.0)
(define global-f32 : f32
  (cast 8.0 : f32))
(define global-i64 : i64
  7)

(extern extern-f64 (:symbol "tl_cabi_extern_f64") : f64)
(extern (fold-f64 [a : i64] [b : i64] [c : f64]) : i64 (:symbol "tl_cabi_gf_f64"))
(extern (fold-f32 [a : i64] [b : f32] [c : i64]) : i64 (:symbol "tl_cabi_gf_f32"))
(extern (fold-mixed [a : i64] [b : i64] [c : i64] [d : f64] [e : f32]) : i64 (:symbol "tl_cabi_gf_mixed"))
(extern (fold-stack
  [s : f64]
  [z : f64]
  [m : Mixed24]
  [a : f64]
  [b : f64]
  [d : Floats16]) : i64 (:symbol "tl_cabi_gf_stack"))
(extern (fold-variadic [a : i64] ...) : i64 (:symbol "tl_cabi_gf_variadic"))
(extern words-f64 (:symbol "tl_cabi_gf_words_f64") : (CFunc
  non-null
  (-> Words24 f64 i64)))
(extern words-f32 (:symbol "tl_cabi_gf_words_f32") : (CFunc
  non-null
  (-> Words24 f32 i64)))
(extern make-words (:symbol "tl_cabi_gf_make_words") : (CFunc
  non-null
  (-> f64 Words24)))

;; The integers swap registers, so each must be read before the other's write.
(define (swap-f64 [a : i64] [b : i64])
  (:cold) : i64
  (fold-f64 b a global-f64))

(define (swap-f32 [a : i64] [b : i64])
  (:cold) : i64
  (fold-f32 b global-f32 a))

(define (swap-extern [a : i64] [b : i64])
  (:cold) : i64
  (fold-f64 b a extern-f64))

(define (swap-mixed [a : i64] [b : i64])
  (:cold) : i64
  (fold-mixed b global-i64 a global-f64 global-f32))

(define (swap-variadic [a : i64] [b : i64])
  (:cold) : i64
  (fold-variadic b a global-f64 global-i64))

;; `d` follows the global in the floating-point registers.
(define (later-floats [s : f64] [z : f64] [d : Floats16])
  (:cold) : i64
  (fold-stack s z (Mixed24 3.0 0 0.0) global-f64 4.0 d))

;; A large struct makes the call's argument types come from the values passed.
(define (pointer-f64)
  (:cold) : i64
  (words-f64 (Words24 1 2 3) global-f64))

(define (pointer-f32)
  (:cold) : i64
  (words-f32 (Words24 1 2 3) global-f32))

(define (pointer-result)
  (:cold) : i64
  (let
    [w : Words24 (make-words global-f64)]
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
  0)