;; #11716: a by-value aggregate is copied to the outgoing stack area while
;; earlier arguments already sit in their registers, so neither scratch register
;; of that copy may be an argument register. Every callee returns the 1-based
;; position of the first argument that arrived wrong, or 0.
(defstruct Words24
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(defstruct Words40
  (:repr c)
  (head Words24)
  (d f64)
  (e f64))

(defstruct Bytes3
  (:repr c)
  (a u8)
  (b u8)
  (c u8))

(defstruct Bytes9
  (:repr c)
  (a Bytes3)
  (b Bytes3)
  (c Bytes3))

(defstruct Bytes27
  (:repr c)
  (a Bytes9)
  (b Bytes9)
  (c Bytes9))

(unsafe
  (extern (f3-w24 [a : f64] [b : f64] [c : f64] [t : Words24]) : i64 (:symbol "tl_cabi_stack_f3_w24")))

(unsafe
  (extern (f4-b27 [a : f32] [b : f64] [c : f32] [d : f64] [t : Bytes27]) : i64 (:symbol "tl_cabi_stack_f4_b27")))

(unsafe
  (extern (mixed
    [a : i64]
    [b : f64]
    [t : Words40]
    [c : f64]
    [d : i64]
    [e : f32]
    [u : Words24]
    [f : f64]
    [g : i64]) : i64 (:symbol "tl_cabi_stack_mixed")))

(unsafe
  (extern (full
    [a : f64]
    [b : f64]
    [c : f64]
    [d : f64]
    [e : f64]
    [f : f64]
    [g : f64]
    [h : f64]
    [i : i64]
    [j : i64]
    [k : i64]
    [l : i64]
    [m : i64]
    [n : i64]
    [t : Words24]
    [u : Words40]) : i64 (:symbol "tl_cabi_stack_full")))

(unsafe
  (extern mixed-ptr (:symbol "tl_cabi_stack_mixed_ptr") : (CFunc
    non-null
    (-> i64 f64 Words40 f64 i64 f32 Words24 f64 i64 i64))))

(unsafe
  (extern (sret [a : f64] [b : f64] [c : f64] [t : Words24]) : Words24 (:symbol "tl_cabi_stack_sret")))

(unsafe
  (extern sret-ptr (:symbol "tl_cabi_stack_sret_ptr") : (CFunc
    non-null
    (-> f64 f64 f64 Words24 Words24))))

(define (bytes3 [first : i64]) : Bytes3
  (Bytes3 (cast first : u8) (cast (+ first 1) : u8) (cast (+ first 2) : u8)))

(define (bytes9 [first : i64]) : Bytes9
  (Bytes9 (bytes3 first) (bytes3 (+ first 3)) (bytes3 (+ first 6))))

;; The scalars reach each call as parameters of a cold function, so no opt
;; level can turn them into constants loaded after the copy.
(define (call-f3 [a : f64] [b : f64] [c : f64] [t : Words24])
  (:cold) : i64
  (unsafe
    (f3-w24 a b c t)))

(define (call-f4 [a : f32] [b : f64] [c : f32] [d : f64] [t : Bytes27])
  (:cold) : i64
  (unsafe
    (f4-b27 a b c d t)))

(define (call-mixed
  [a : i64]
  [b : f64]
  [c : f64]
  [d : i64]
  [e : f32]
  [f : f64]
  [g : i64]
  [t : Words24]
  [u : Words40])
  (:cold) : i64
  (unsafe
    (mixed a b u c d e t f g)))

(define (call-mixed-ptr
  [a : i64]
  [b : f64]
  [c : f64]
  [d : i64]
  [e : f32]
  [f : f64]
  [g : i64]
  [t : Words24]
  [u : Words40])
  (:cold) : i64
  ((unsafe
      mixed-ptr)
    a
    b
    u
    c
    d
    e
    t
    f
    g))

(define (call-full
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]
  [h : f64]
  [i : i64]
  [t : Words24]
  [u : Words40])
  (:cold) : i64
  (let
    [j : i64 (+ i 1)]
    [k : i64 (+ i 2)]
    [l : i64 (+ i 3)]
    [m : i64 (+ i 4)]
    [n : i64 (+ i 5)]
    (unsafe
      (full a b c d e f g h i j k l m n t u))))

(define (sret-position [r : Words24]) : i64
  (if (and (= r.b 77) (= r.c 88))
    r.a
    5))

(define (call-sret [a : f64] [b : f64] [c : f64] [t : Words24])
  (:cold) : i64
  (sret-position
    (unsafe
      (sret a b c t))))

(define (call-sret-ptr [a : f64] [b : f64] [c : f64] [t : Words24])
  (:cold) : i64
  (sret-position
    ((unsafe
        sret-ptr)
      a
      b
      c
      t)))

;; A large tuple travels on the stack through the internal convention as well,
;; in a direct call and in the adapter a function value is called through.
(define (native
  [a : f64]
  [b : f64]
  [c : f64]
  [t : (Tuple i64 i64 i64)]
  [d : f64]
  [i : i64])
  (:cold) : i64
  (cond
    [(!= a 1.0) 1]
    [(!= b 2.0) 2]
    [(!= c 3.0) 3]
    [(or
        (!= (tuple-ref t 0) 10)
        (!= (tuple-ref t 1) 11)
        (!= (tuple-ref t 2) 12))
      4]
    [(!= d 5.0) 5]
    [(!= i 6) 6]
    [else 0]))

(define (call-native
  [a : f64]
  [b : f64]
  [c : f64]
  [t : (Tuple i64 i64 i64)]
  [d : f64]
  [i : i64])
  (:cold) : i64
  (+ (native a b c t d i) 0))

(define (call-value
  [f : (-> f64 f64 f64 (Tuple i64 i64 i64) f64 i64 i64)]
  [a : f64]
  [b : f64]
  [c : f64]
  [t : (Tuple i64 i64 i64)]
  [d : f64]
  [i : i64])
  (:cold) : i64
  (+ (f a b c t d i) 0))

(define (main) : i64
  (let
    [w24 : Words24 (Words24 10 11 12)]
    [t24 : (Tuple i64 i64 i64) (tuple 10 11 12)]
    [w40 : Words40 (Words40 (Words24 20 21 22) 23.0 24.0)]
    [b27 : Bytes27 (Bytes27 (bytes9 50) (bytes9 59) (bytes9 68))]
    [f3 : i64 (call-f3 1.0 2.0 3.0 w24)]
    [f4 : i64 (call-f4 (cast 1.0 : f32) 2.0 (cast 3.0 : f32) 4.0 b27)]
    [mix : i64 (call-mixed 1 2.0 4.0 5 (cast 6.0 : f32) 8.0 9 w24 w40)]
    [mix-ptr : i64 (call-mixed-ptr 1 2.0 4.0 5 (cast 6.0 : f32) 8.0 9 w24 w40)]
    [all : i64 (call-full 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9 w24 w40)]
    [ret : i64 (call-sret 1.0 2.0 3.0 w24)]
    [ret-ptr : i64 (call-sret-ptr 1.0 2.0 3.0 w24)]
    [direct : i64 (call-native 1.0 2.0 3.0 t24 5.0 6)]
    [value : i64 (call-value native 1.0 2.0 3.0 t24 5.0 6)]
    (when (!= f3 0) (return (+ 50 f3)))
    (when (!= f4 0) (return (+ 60 f4)))
    (when (!= mix 0) (return (+ 70 mix)))
    (when (!= mix-ptr 0) (return (+ 80 mix-ptr)))
    (when (!= all 0) (return (+ 90 all)))
    (when (!= ret 0) (return (+ 110 ret)))
    (when (!= ret-ptr 0) (return (+ 120 ret-ptr)))
    (when (!= direct 0) (return (+ 130 direct)))
    (when (!= value 0) (return (+ 140 value)))
    42))