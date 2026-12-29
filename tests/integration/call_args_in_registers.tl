;; Call arguments of mixed kinds that live in registers: in the place of
;; another argument, trading places, beyond the argument registers, and read
;; again after the call. Exits 42, or with the number of the first wrong check.
;; C side: benchmarks/call_args_in_registers/baseline.c.
(import stdlib.string)

(defstruct Pair
  (a i64)
  (b i64))

(defstruct Words
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(defstruct Mixed
  (:repr c)
  (a i64)
  (b f64))

(unsafe
  (extern (c-weigh [a : i64] [x : f64] [b : i32] [y : f32] [c : i64] [z : f64]) : i64 (:symbol "call_args_c_weigh")))

(unsafe
  (extern c-weigh-ptr (:symbol "call_args_c_weigh_ptr") : (CFunc
    non-null
    (-> i64 f64 i32 f32 i64 f64 i64))))

(unsafe
  (extern (c-struct [x : f64] [w : Words] [a : i64] [y : f64]) : i64 (:symbol "call_args_c_struct")))

(unsafe
  (extern (c-pair [x : f64] [a : i64] [y : f64] [b : i64]) : Mixed (:symbol "call_args_c_pair")))

(unsafe
  (extern (c-variadic [n : i64] ...) : i64 (:symbol "call_args_c_variadic")))

(define seen : i64
  0)

(define (opaque [x : i64])
  (:cold) : i64
  (set! seen (+ seen 1))
  (if (= seen -1)
    0
    x))

(define (int [x : f64]) : i64
  (cast x : i64))

(define (weigh [a : i64] [x : f64] [b : i32] [y : f32] [c : i64] [z : f64])
  (:cold) : i64
  (set! seen (+ seen 1))
  (+
    a
    (* 10 (int x))
    (* 100 (cast b : i64))
    (* 1000 (cast y : i64))
    (* 10000 c)
    (* 100000 (int z))))

;; Every argument in the register of another one, and all read again.
(define (rotated [c : i64] [z : f64] [a : i64] [x : f64] [b : i32] [y : f32])
  (:cold) : i64
  (let
    [r : i64 (weigh a x b y c z)]
    (+ r (* 1000000 (+ a c (cast b : i64) (int x) (cast y : i64) (int z))))))

;; Values trade registers on every turn of a loop, and are arguments of a call.
(define (traded [n : i64] [a : i64] [c : i64] [x : f64] [z : f64] [sum : i64])
  (:cold) : i64
  (if (= n 0)
    (+ (* 10 sum) (- a c) (int (- x z)))
    (traded
      (- n 1)
      c
      a
      z
      x
      (+ sum (weigh a x (cast c : i32) (cast z : f32) c z)))))

(define (many
  [a : i64]
  [r : f64]
  [b : i64]
  [s : f32]
  [c : i64]
  [t : f64]
  [d : i64]
  [u : f64]
  [e : i64]
  [v : f32]
  [f : i64]
  [w : f64]
  [g : i64]
  [x : f64]
  [h : i64]
  [y : f64]
  [i : i64]
  [z : f64]
  [j : i64]
  [q : f32])
  (:cold) : i64
  (set! seen (+ seen 1))
  (+
    (+ a (* 2 b) (* 3 c) (* 5 d) (* 7 e) (* 11 f) (* 13 g) (* 17 h) (* 19 i))
    (* 23 j)
    (* 29 (int r))
    (* 31 (cast s : i64))
    (* 37 (int t))
    (* 41 (int u))
    (* 43 (cast v : i64))
    (* 47 (int w))
    (* 53 (int x))
    (* 59 (int y))
    (* 61 (int z))
    (* 67 (cast q : i64))))

;; More arguments of both kinds than registers. The sums live in registers.
(define (crowded [a : i64] [b : i64] [x : f64] [y : f64] [s : f32])
  (:cold) : i64
  (let
    [c : i64 (+ a b)]
    [d : i64 (- a b)]
    [z : f64 (+ x y)]
    [w : f64 (- x y)]
    [first : i64 (many d z c s b w a y c s d x b z a w d y c s)]
    [second : i64 (many c w a s d z b x a s c y d w b z a x d s)]
    (+ first (* 100000 second) a b c d (int (+ x y z w)))))

(define (tail [z : f64] [c : i64] [y : f32] [b : i32] [x : f64] [a : i64])
  (:cold) : i64
  (weigh a x b y c z))

(define (indirect
  [f : (-> i64 f64 i32 f32 i64 f64 i64)]
  [x : f64]
  [a : i64]
  [z : f64]
  [c : i64]
  [y : f32]
  [b : i32])
  (:cold) : i64
  (let
    [r : i64 (f a x b y c z)]
    (+ r (f c z b y a x))))

(define (indirect-tail
  [x : f64]
  [a : i64]
  [f : (-> i64 f64 i32 f32 i64 f64 i64)]
  [z : f64]
  [c : i64]
  [y : f32]
  [b : i32])
  (:cold) : i64
  (f a x b y c z))

(define (platform [z : f64] [c : i64] [x : f64] [a : i64] [y : f32] [b : i32])
  (:cold) : i64
  (let
    [r : i64
      (unsafe
        (c-weigh a x b y c z))]
    [s : i64
      ((unsafe
          c-weigh-ptr)
        c
        z
        b
        y
        a
        x)]
    [m : Mixed
      (unsafe
        (c-pair z c x a))]
    (+ r s m.a (int m.b) a c (int (+ x z)))))

(define (structs [y : f64] [a : i64] [w : Words] [x : f64])
  (:cold) : i64
  (let
    [r : i64
      (unsafe
        (c-struct x w a y))]
    (+
      r
      (unsafe
        (c-struct y w w.b x))
      a
      (int (- x y)))))

(define (variadic [x : f64] [a : i64] [y : f64] [b : i64])
  (:cold) : i64
  (let
    [r : i64
      (unsafe
        (c-variadic 3 b y a))]
    [s : i64
      (unsafe
        (c-variadic 9 a x b y a x b y a))]
    (+ r s a b (int (+ x y)))))

(define (grouped-callee
  [x : f64]
  [p : Pair]
  [a : i64]
  [name : (& str)]
  [y : f64])
  (:cold) : i64
  (set! seen (+ seen 1))
  (+
    (int x)
    (* 10 p.a)
    (* 100 p.b)
    (* 1000 a)
    (* 10000 (string.string-length name))
    (* 100000 (int y))))

(define (grouped
  [y : f64]
  [a : i64]
  [p : Pair]
  [x : f64]
  [name : (& str)]
  [f : (-> f64 Pair i64 (& str) f64 i64)])
  (:cold) : i64
  (let
    [r : i64 (grouped-callee x p a name y)]
    (+ r (f y p p.b name x) a p.a (int (- x y)))))

(define (lane [i : i64] [x : f64] [k : i64] [y : f64])
  (:cold) : i64
  (+
    (* i k)
    (if (< x y)
      3
      5)))

(define (lanes [y : f64] [k : i64] [x : f64])
  (:cold) : i64
  (let
    [out : (Array i64 11) (make-array i64 11)]
    (foreach ([i : i64 0 11]) (set! (array-ref out i) (lane i x k y)))
    (+ (array-ref out 1) (* 1000 (array-ref out 10)) k (int (- x y)))))

;; Constants on the stack, beside floats that fill the argument registers.
(define (floats
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]
  [h : f64]
  [i : f64]
  [j : f64])
  (:cold) : i64
  (set! seen (+ seen 1))
  (+
    (+ (int a) (* 2 (int b)) (* 3 (int c)) (* 5 (int d)) (* 7 (int e)))
    (+
      (* 11 (int f))
      (* 13 (int g))
      (* 17 (int h))
      (* 19 (int i))
      (* 23 (int j)))))

(define (constants [x : f64] [y : f64] [z : f64])
  (:cold) : i64
  (+
    (floats z x y y x z z y 3.0 7.0)
    (* 1000 (floats y z x x y y x z 7.0 3.0))
    (int x)))

(define (main) : i64
  (let
    [a : i64 (opaque 1)]
    [b : i32 (cast (opaque 3) : i32)]
    [c : i64 (opaque 5)]
    [x : f64 (cast (opaque 2) : f64)]
    [y : f32 (cast (opaque 4) : f32)]
    [z : f64 (cast (opaque 6) : f64)]
    [p : Pair (Pair (opaque 7) (opaque 8))]
    [w : Words (Words (opaque 7) (opaque 8) (opaque 9))]
    (cond
      [(!= (rotated c z a x b y) 21654321) 1]
      [(!= (traded 3 a c x z 0) 15252078) 2]
      [(!= (crowded c a z x y) 275602568) 3]
      [(!= (tail z c y b x a) 654321) 4]
      [(!= (indirect weigh x a z c y b) 868686) 5]
      [(!= (indirect-tail x a weigh z c y b) 654321) 6]
      [(!= (platform z c x a y b) 868741) 7]
      [(!= (structs z a w x) 909745) 8]
      [(!= (variadic x a z c) 125613136) 9]
      [(!= (grouped z a p x "four" grouped-callee) 890752) 10]
      [(!= (lanes z c x) 53009) 11]
      [(!= (constants x (cast c : f64) z) 453513) 12]
      [else 42])))