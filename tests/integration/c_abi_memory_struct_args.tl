;; A C call passes a large struct by value wherever the arguments before it put
;; it: after a 12-byte struct, which takes two argument places on System V
;; (#11726), and in a variadic call, where the hidden result pointer also comes
;; first. A `unit` argument after an integer literal is not a struct. A struct of
;; one integer goes in a register, so the registers of the other arguments are read
;; before any is written.
;; C side: benchmarks/c_abi_memory_struct_args/baseline.c.
(defstruct Word8
  (:repr c)
  (a i64))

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
  (extern (words12 [x : Words12] [y : Words24] [k : i64]) : i64 (:symbol "tl_cabi_words12")))

(unsafe
  (extern (floats12 [x : Floats12] [y : Words24] [k : i64]) : i64 (:symbol "tl_cabi_floats12")))

(unsafe
  (extern (words12-sret [x : Words12] [y : Words24] [k : i64]) : Words24 (:symbol "tl_cabi_words12_sret")))

(unsafe
  (extern words12-ptr (:symbol "tl_cabi_words12_ptr") : (CFunc
    non-null
    (-> Words12 Words24 i64 i64))))

(unsafe
  (extern (unit-after-int
    [y : Words24]
    [p : i64]
    [n : i64]
    [u : unit]
    [k : i64]) : i64 (:symbol "tl_cabi_unit_after_int")))

(unsafe
  (extern (word8 [x : Word8] [b : i64] [c : i64]) : i64 (:symbol "tl_cabi_word8")))

(unsafe
  (extern (variadic-sret [d : f64] ...) : Words24 (:symbol "tl_cabi_variadic_sret")))

;; The arguments are the caller's own parameters.
(define (forward-words12 [x : Words12] [y : Words24] [k : i64])
  (:cold) : i64
  (unsafe
    (words12 x y k)))

(define (forward-floats12 [x : Floats12] [y : Words24] [k : i64])
  (:cold) : i64
  (unsafe
    (floats12 x y k)))

(define (forward-pointer [x : Words12] [y : Words24] [k : i64])
  (:cold) : i64
  ((unsafe
      words12-ptr)
    x
    y
    k))

(define (forward-sret [x : Words12] [y : Words24] [k : i64])
  (:cold) : i64
  (let
    [r : Words24
      (unsafe
        (words12-sret x y k))]
    (+ (* (+ (* r.a 1000) r.b) 10) r.c)))

;; The arguments are local structs.
(define (local-words12 [k : i64])
  (:cold) : i64
  (let
    [x : Words12 (Words12 1 2 3)]
    [y : Words24 (Words24 4 5 6)]
    (unsafe
      (words12 x y k))))

(define (call-unit [y : Words24] [p : i64])
  (:cold) : i64
  (unsafe
    (unit-after-int y p 5 unit 6)))

;; `c` arrives in the register that passes `b`.
(define (swap-word8 [_first : i64] [c : i64] [b : i64] [x : Word8])
  (:cold) : i64
  (unsafe
    (word8 x b c)))

(define (call-variadic [d : f64] [y : Words24] [k : i64])
  (:cold) : i64
  (let
    [r : Words24
      (unsafe
        (variadic-sret d 2 1.5 y k))]
    (+ (* (+ (* r.a 1000) r.b) 10) r.c)))

(define (main) : i64
  (let
    [x : Words12 (Words12 1 2 3)]
    [y : Words24 (Words24 4 5 6)]
    (cond
      [(!= (forward-words12 x y 7) 1234567) 1]
      [(!= (forward-floats12 (Floats12 1.0 2.0 3.0) y 7) 1234567) 2]
      [(!= (forward-pointer x y 7) 1234567) 3]
      [(!= (forward-sret x y 7) 1234567) 4]
      [(!= (local-words12 7) 1234567) 5]
      [(!= (call-unit (Words24 1 2 3) 4) 123456) 6]
      [(!= (call-variadic 0.5 y 7) 1234567) 7]
      [(!= (swap-word8 0 3 2 (Word8 1)) 123) 8]
      [else 42])))