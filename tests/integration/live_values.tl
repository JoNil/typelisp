(import stdlib.io)
(import stdlib.iterator)

;; Every operation that needs registers of its own runs between 3 and 15 live
;; values: a scratch or a fixed register taken from one of them, or an operand
;; overwritten before its last read, changes the result. `reference` runs the
;; same operation as a call with nothing live around it.
(defstruct Box
  (a i64)
  (b i64)
  (c i64))

(defstruct World
  (ints (Array i64 8))
  (boxes (Array Box 4))
  (bytes (Array u8 8))
  (reals (Array f64 4)))

(defstruct IntPair
  (a i64)
  (b i64))

(defstruct MixedPair
  (a f64)
  (b i64))

(defstruct FloatPair
  (a f64)
  (b f64))

(define int-pair : IntPair
  (IntPair 0 0))
(define mixed-pair : MixedPair
  (MixedPair 0.0 0))
(define float-pair : FloatPair
  (FloatPair 0.0 0.0))
(define counter : i64
  0)
(define limit : i64
  0)

(define (minus [a : i64] [b : i64])
  (:cold) : i64
  (- a b))

(define (weigh [a : i64] [b : i64])
  (:cold) : i64
  (+ (* a 3) b))

(defmacro (mix [r : Expr] [v : Expr]) : i64
  `(bit-and (+ (* ,r 31) ,v) 0xffffffffff))

;; Holds three words of `p` across `body`. They are rotated in memory first, so
;; no later load can bring them back.
(defmacro (hold [p : Expr] [i : Expr] [body : Expr]) : i64
  `(let
    [u : i64 (array-ref ,p ,i)]
    [v : i64 (array-ref ,p (+ ,i 1))]
    [t : i64 (array-ref ,p (+ ,i 2))]
    (set! (array-ref ,p ,i) v)
    (set! (array-ref ,p (+ ,i 1)) t)
    (set! (array-ref ,p (+ ,i 2)) u)
    (mix (mix (mix ,body u) v) t)))

;; Runs `body` under 3, 6, 9, 12 and 15 held words; `k` differs each time.
(defmacro (levels [p : Expr] [k : Expr] [body : Expr]) : i64
  `(let
    [h : i64 0]
    (set! ,k (next-k ,p))
    (set! h (mix h (hold ,p 0 ,body)))
    (set! ,k (next-k ,p))
    (set! h (mix h (hold ,p 0 (hold ,p 3 ,body))))
    (set! ,k (next-k ,p))
    (set! h (mix h (hold ,p 0 (hold ,p 3 (hold ,p 6 ,body)))))
    (set! ,k (next-k ,p))
    (set! h (mix h (hold ,p 0 (hold ,p 3 (hold ,p 6 (hold ,p 9 ,body))))))
    (set! ,k (next-k ,p))
    (set!
      h
      (mix h (hold ,p 0 (hold ,p 3 (hold ,p 6 (hold ,p 9 (hold ,p 12 ,body)))))))
    h))

(define (next-k [p : (&mut (Array i64 16))])
  (:cold) : i64
  (set! (array-ref p 15) (bit-and (+ (* (array-ref p 15) 5) 3) 255))
  (array-ref p 15))

(define (reference
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]
  [op : (-> (&mut World) i64 i64 i64 i64)])
  (:cold) : i64
  (let
    [h : i64 0]
    (for [n (iterator.range 1 6)]
      (let
        [k : i64 (next-k p)]
        [r : i64 (op w x y k)]
        (for [g (iterator.range 0 n)]
          (let
            [i : i64 (* 3 (- (- n g) 1))]
            [u : i64 (array-ref p i)]
            (set! (array-ref p i) (array-ref p (+ i 1)))
            (set! (array-ref p (+ i 1)) (array-ref p (+ i 2)))
            (set! (array-ref p (+ i 2)) u)
            (set! r (mix (mix (mix r u) (array-ref p i)) (array-ref p (+ i 1))))))
        (set! h (mix h r))))
    h))

;; Two loads fold into one sum that a remainder takes; one load is stored back.
(defmacro (do-load-pair [ints : Expr] [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [i : i64 (bit-and (+ ,x ,k) 7)]
    [j : i64 (bit-and (+ ,y ,k) 7)]
    [s : i64 (+ (array-ref ,ints i) (array-ref ,ints j))]
    (set! (array-ref ,ints j) (% s 1009))
    (+ (% s 7) (array-ref ,ints i))))

(define (alone-load-pair [w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-load-pair w.ints x y k))

(define (held-load-pair
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-load-pair w.ints x y k))))

;; The dividend is read again after its quotient and remainder are stored.
(defmacro (do-const-div [ints : Expr] [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [d : i64 (- (+ ,x ,k) ,y)]
    (set! (array-ref ,ints 5) (/ d 7))
    (set! (array-ref ,ints 6) (% d 10))
    (set! (array-ref ,ints 7) (/ d -4))
    (+ d (- (array-ref ,ints 5) (array-ref ,ints 6)))))

(define (alone-const-div [w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-const-div w.ints x y k))

(define (held-const-div
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-const-div w.ints x y k))))

;; Quotient and remainder by values that stay live, in both operand orders.
(defmacro (do-dynamic-div [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [d : i64 (+ (bit-and ,k 15) 1)]
    [e : i64 (bit-or ,y 1)]
    (+ (+ (/ ,x d) (* 3 (% ,x d))) (+ (/ (+ ,x ,k) e) (+ (% ,k e) (+ d e))))))

(define (alone-dynamic-div [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-dynamic-div x y k))

(define (held-dynamic-div
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-dynamic-div x y k))))

;; Counts and values trade places, so each of them wants %rcx once.
(defmacro (do-shifts [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [c : i64 (bit-and (+ ,y ,k) 15)]
    [s : i64 (shl (bit-and ,x 255) c)]
    [t : i64 (shr s (bit-and ,x 7))]
    (+ (+ s t) (+ (shl c (bit-and ,k 3)) (shr ,x c)))))

(define (alone-shifts [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-shifts x y k))

(define (held-shifts
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-shifts x y k))))

;; Memory is updated in place and read back through another index.
(defmacro (do-update [ints : Expr] [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [i : i64 (bit-and ,k 7)]
    (set! (array-ref ,ints i) (bit-and (+ (array-ref ,ints i) ,x) 65535))
    (set! (array-ref ,ints (bit-xor i 1)) (- (array-ref ,ints i) ,y))
    (- (array-ref ,ints (bit-xor i 1)) (array-ref ,ints i))))

(define (alone-update [w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-update w.ints x y k))

(define (held-update
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-update w.ints x y k))))

;; A loaded word is compared with a live value in both operand orders.
(defmacro (do-load-branch [ints : Expr] [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [v : i64 (array-ref ,ints (bit-and ,k 7))]
    [r : i64 0]
    (if (< v ,x)
      (set! r (+ ,y 1))
      (set! r (- ,y ,k)))
    (when (< ,y (array-ref ,ints (bit-and ,x 7))) (set! r (+ r ,x)))
    (when (= (array-ref ,ints 3) (bit-and ,k 3)) (set! r (+ r 5)))
    r))

(define (alone-load-branch [w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-load-branch w.ints x y k))

(define (held-load-branch
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-load-branch w.ints x y k))))

;; Runs of 24-byte copies whose sources and targets are both computed.
(defmacro (do-copies [boxes : Expr] [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [i : i64 (bit-and ,k 3)]
    [j : i64 (bit-and (+ ,x i) 3)]
    (set! (array-ref ,boxes i) (Box ,x ,k ,y))
    (set! (array-ref ,boxes j) (array-ref ,boxes (bit-xor i 1)))
    (set! (array-ref ,boxes (bit-xor j 1)) (array-ref ,boxes i))
    (let
      [b : Box (array-ref ,boxes j)]
      [c : Box (array-ref ,boxes (bit-xor j 1))]
      (+ (+ b.a (* 3 b.b)) (+ (* 5 b.c) (+ (* 7 c.a) (+ (* 11 c.b) c.c)))))))

(define (alone-copies [w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-copies w.boxes x y k))

(define (held-copies
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-copies w.boxes x y k))))

;; A callee held in a register while the arguments take theirs.
(defmacro (do-indirect [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [f : (-> i64 i64 i64)
      (if (< (bit-and ,k 7) 4)
        minus
        weigh)]
    (+ (f ,y ,x) (+ (f ,k ,y) (f (f ,x ,k) 3)))))

(define (alone-indirect [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-indirect x y k))

(define (held-indirect
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-indirect x y k))))

;; Pairs of words go to globals in every register class mix.
(defmacro (do-global-pairs [x : Expr] [y : Expr] [k : Expr]) : i64
  `(begin
    (set! int-pair (IntPair (+ ,x ,k) (- ,y ,k)))
    (set! mixed-pair (MixedPair (cast (- ,x ,k) : f64) (+ ,y ,k)))
    (set! float-pair (FloatPair (cast (+ ,x 1) : f64) (cast (- ,y 1) : f64)))
    (+
      (+ int-pair.a (* 3 int-pair.b))
      (+
        (+ (cast mixed-pair.a : i64) (* 5 mixed-pair.b))
        (+ (* 7 (cast float-pair.a : i64)) (* 11 (cast float-pair.b : i64)))))))

(define (alone-global-pairs [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-global-pairs x y k))

(define (held-global-pairs
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-global-pairs x y k))))

;; Loop variables swap, rotate and take constants on the same edge.
(defmacro (do-edges [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [a : i64 ,x]
    [b : i64 ,y]
    [c : i64 ,k]
    [d : i64 1]
    [n : i64 (+ (bit-and ,k 3) 2)]
    (while (> n 0)
      (let
        [t : i64 a]
        (set! a b)
        (set! b (+ c 1))
        (set! c t)
        (when (> (bit-and t 1) 0) (set! d t))
        (when (= (bit-and t 3) 0) (set! c 0)))
      (set! n (- n 1)))
    (+ (+ a (* 3 b)) (+ (* 5 c) (* 7 d)))))

(define (alone-edges [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-edges x y k))

(define (held-edges
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-edges x y k))))

;; Loop variables of two words swap with each other and with single words.
(defmacro (do-pair-edges [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [p : IntPair (IntPair ,x ,y)]
    [q : IntPair (IntPair ,k (+ ,x 1))]
    [m : MixedPair (MixedPair (cast ,x : f64) ,k)]
    [o : MixedPair (MixedPair (cast ,y : f64) ,x)]
    [a : i64 ,y]
    [b : i64 ,k]
    [n : i64 (+ (bit-and ,k 3) 2)]
    (while (> n 0)
      (let
        [t : IntPair p]
        [u : MixedPair m]
        [c : i64 a]
        (set! a b)
        (set! b c)
        (set! p q)
        (set! q t)
        (set! m o)
        (set! o u)
        (when
          (= (bit-and c 1) 0)
          (set! q (IntPair b t.a))
          (set! o (MixedPair u.a a))))
      (set! n (- n 1)))
    (+
      (+ (+ p.a (* 3 p.b)) (+ (* 5 q.a) (* 7 q.b)))
      (+
        (+ (cast m.a : i64) (* 11 m.b))
        (+ (+ (* 13 (cast o.a : i64)) (* 17 o.b)) (- a b))))))

(define (alone-pair-edges [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-pair-edges x y k))

(define (held-pair-edges
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-pair-edges x y k))))

;; Narrow loads, stores and compares through live indexes.
(defmacro (do-bytes [bytes : Expr] [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [i : i64 (bit-and (+ ,x ,k) 7)]
    [j : i64 (bit-and (+ ,y 3) 7)]
    (set! (array-ref ,bytes i) (cast (bit-and (- ,x ,k) 255) : u8))
    (set! (array-ref ,bytes j) (array-ref ,bytes (bit-xor i 1)))
    (+
      (cast (array-ref ,bytes i) : i64)
      (if (> (array-ref ,bytes j) (cast 127 : u8))
        (- i j)
        (+ ,x j)))))

(define (alone-bytes [w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-bytes w.bytes x y k))

(define (held-bytes
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-bytes w.bytes x y k))))

;; Float operands in both orders, converted both ways and compared.
(defmacro (do-floats [reals : Expr] [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [a : f64 (cast (+ ,x ,k) : f64)]
    [b : f64 (cast ,y : f64)]
    [c : f64 (array-ref ,reals (bit-and ,k 3))]
    [d : f64 (array-ref ,reals (bit-and ,x 3))]
    (set! (array-ref ,reals (bit-and ,y 3)) (- d a))
    (+
      (+ (cast (- c (- a b)) : i64) (cast (/ (- b a) 4.0) : i64))
      (if (< c d)
        (cast (+ a d) : i64)
        (cast (* b 3.0) : i64)))))

(define (alone-floats [w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-floats w.reals x y k))

(define (held-floats
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-floats w.reals x y k))))

;; A dispatch over a dense index that is read again behind it.
(defmacro (do-switch [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [i : i64 (bit-and (+ ,x ,k) 7)]
    [r : i64
      (match i
        [0 (+ ,x 5)]
        [1 (- ,y ,k)]
        [2 (* ,k 11)]
        [3 (+ ,y 13)]
        [4 (- ,k 17)]
        [5 (* ,x 3)]
        [_ (+ ,x ,y)])]
    (+ (* r 5) (- i ,k))))

(define (alone-switch [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-switch x y k))

(define (held-switch
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-switch x y k))))

;; An inline allocation, filled and read back past bounds checks.
(defmacro (do-allocate [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [n : i64 (+ (bit-and ,k 3) 5)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [i : i64 (bit-and ,x 3)]
    (set! (array-ref xs i) (+ ,x ,k))
    (set! (array-ref xs (+ i 1)) (- (array-ref xs i) ,y))
    (+
      (array-ref xs (- n 1))
      (+ (* 3 (array-ref xs (+ i 1))) (array-length xs)))))

(define (alone-allocate [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-allocate x y k))

(define (held-allocate
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-allocate x y k))))

;; Global words as operands, updated in place and compared.
(defmacro (do-globals [x : Expr] [y : Expr] [k : Expr]) : i64
  `(begin
    (set! counter (+ counter ,x))
    (set! limit (bit-xor limit ,k))
    (+
      (if (< counter limit)
        (- counter ,y)
        (+ limit ,k))
      (if (= (bit-and counter 1) (bit-and ,y 1))
        ,x
        (* limit 3)))))

(define (alone-globals [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-globals x y k))

(define (held-globals
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-globals x y k))))

;; Signed and unsigned narrow values widen, compare and divide by type.
(defmacro (do-widths [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [a : i32 (cast (- (* ,x 0x1000003) ,k) : i32)]
    [b : u32 (cast (* ,y 0x1000005) : u32)]
    [c : i8 (cast (+ ,x ,k) : i8)]
    [d : u16 (cast (- ,y ,k) : u16)]
    (+
      (+
        (if (< a (cast ,y : i32))
          (cast a : i64)
          (cast b : i64))
        (if (< b (cast ,k : u32))
          (cast c : i64)
          (cast d : i64)))
      (+
        (cast (/ a (cast 7 : i32)) : i64)
        (+
          (cast (/ b (cast 10 : u32)) : i64)
          (cast (shr (cast (- ,x ,k) : u64) (cast 60 : u64)) : i64))))))

(define (alone-widths [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-widths x y k))

(define (held-widths
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-widths x y k))))

;; Conditions that pick between live values, one of them the result.
(defmacro (do-select [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [m : i64
      (if (< ,x ,y)
        ,x
        ,y)]
    [n : i64
      (if (< (cast ,x : u64) (cast ,k : u64))
        m
        ,k)]
    [b : bool (< n (+ m 3))]
    (+
      (if b
        n
        (- m ,y))
      (if (and b (> ,x ,k))
        1
        (+ n 2)))))

(define (alone-select [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-select x y k))

(define (held-select
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-select x y k))))

;; Accesses beside an index that is read again, in the same and in other widths.
(defmacro (do-offsets
  [ints : Expr]
  [boxes : Expr]
  [bytes : Expr]
  [reals : Expr]
  [x : Expr]
  [y : Expr]
  [k : Expr]) : i64
  `(let
    [i : i64 (+ (bit-and (+ ,x ,k) 3) 1)]
    [j : i64 (bit-and (+ ,y ,k) 1)]
    [c : f64 (cast (- ,y ,k) : f64)]
    (set! (array-ref ,ints (+ i 1)) (- ,x (array-ref ,ints (- i 1))))
    (set! (array-ref ,bytes (- i 1)) (array-ref ,bytes (+ i 2)))
    (set!
      (array-ref ,reals j)
      (+ (- c (array-ref ,reals (+ j 1))) (array-ref ,reals (+ j 2))))
    (+
      (+
        (- (array-ref ,ints (+ i 1)) (array-ref ,ints i))
        (- (array-ref ,boxes (+ j 1)).b (array-ref ,boxes j).c))
      (+
        (+ ,y (cast (array-ref ,bytes (+ i 1)) : i64))
        (+
          (cast (* (array-ref ,reals j) (array-ref ,reals j)) : i64)
          (- i (* 5 j)))))))

(define (alone-offsets [w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-offsets w.ints w.boxes w.bytes w.reals x y k))

(define (held-offsets
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-offsets w.ints w.boxes w.bytes w.reals x y k))))

;; Results of one operand that is read again.
(defmacro (do-unary [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [a : i64 (- 0 (+ ,x ,k))]
    [b : i64 (bit-not a)]
    [c : f64 (- 0.0 (cast (- ,y ,k) : f64))]
    (+
      (+ (- a (* 3 b)) (* 5 (bit-xor ,y a)))
      (+ (* 7 (cast (- c 0.5) : i64)) (cast c : i64)))))

(define (alone-unary [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-unary x y k))

(define (held-unary
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-unary x y k))))

;; An instruction that writes four fixed registers.
(defmacro (do-cpuid [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [a : i64 (cast (cpuid-ebx (bit-and ,k 0) ,y) : i64)]
    [b : i64 (cast (cpuid-edx (bit-and ,x 0) ,k) : i64)]
    (+ (- a (* 3 b)) (- ,x (* 5 ,k)))))

(define (alone-cpuid [_w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-cpuid x y k))

(define (held-cpuid
  [p : (&mut (Array i64 16))]
  [_w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-cpuid x y k))))

;; The same without bounds checks: sums that only an address needs.
(defmacro (do-raw-offsets [ints : Expr] [x : Expr] [y : Expr] [k : Expr]) : i64
  `(let
    [own : (Array i64 8) ,ints]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of (array-ref own 0)))]
    [i : i64 (+ (bit-and (+ ,x ,k) 3) 1)]
    [a : i64
      (unsafe
        (ptr-read (ptr-offset p i)))]
    [b : i64
      (unsafe
        (ptr-read (ptr-offset p (- i 1))))]
    [c : i64
      (unsafe
        (ptr-read (ptr-offset p (+ i 3))))]
    (unsafe
      (ptr-write! (ptr-offset p (+ i 1)) (- a b)))
    (set! (array-ref ,ints i) (array-ref own (+ i 1)))
    (+
      (- (* a 3) b)
      (+
        (* c ,y)
        (-
          i
          (unsafe
            (ptr-read (ptr-offset p (- i 1)))))))))

(define (alone-raw-offsets [w : (&mut World)] [x : i64] [y : i64] [k : i64])
  (:cold) : i64
  (do-raw-offsets w.ints x y k))

(define (held-raw-offsets
  [p : (&mut (Array i64 16))]
  [w : (&mut World)]
  [x : i64]
  [y : i64]) : i64
  (let
    [k : i64 0]
    (levels p k (do-raw-offsets w.ints x y k))))

(define (new-world [s : i64])
  (:cold) : World
  (World
    (array s 3 -8 1 (+ s 40) 250 -77 9)
    (array (Box 1 2 s) (Box 4 s 6) (Box s 8 9) (Box 10 11 12))
    (array
      (cast 1 : u8)
      (cast 200 : u8)
      (cast 30 : u8)
      (cast 127 : u8)
      (cast 128 : u8)
      (cast 255 : u8)
      (cast 0 : u8)
      (cast 77 : u8))
    (array 1.5 -2.0 (cast s : f64) 1000.25)))

(define (new-held [s : i64])
  (:cold) : (Array i64 16)
  (let
    [p : (Array i64 16) (make-array i64 16)]
    (for [i (iterator.range 0 16)]
      (set! (array-ref p i) (+ (* (+ i s) 0x10001) (* i i))))
    p))

(define (check
  [name : String]
  [held : (-> (&mut (Array i64 16)) (&mut World) i64 i64 i64)]
  [alone : (-> (&mut World) i64 i64 i64 i64)])
  (:cold) : i64
  (let
    [bad : i64 0]
    (for [s (iterator.range 0 24)]
      (let
        [p : (Array i64 16) (new-held s)]
        [q : (Array i64 16) (new-held s)]
        [w : World (new-world s)]
        [v : World (new-world s)]
        [x : i64 (- (* s 37) 200)]
        [y : i64 (- 90 (* s 11))]
        [_a : unit (set-globals! s)]
        [got : i64 (held (&mut p) (&mut w) x y)]
        [_b : unit (set-globals! s)]
        [want : i64 (reference (&mut q) (&mut v) x y alone)]
        (when (or (!= got want) (!= (sum (& w)) (sum (& v)))) (set! bad 1))))
    (when (= bad 1) (io.println "{} differs" name))
    bad))

(define (set-globals! [s : i64])
  (:cold) : unit
  (set! counter (* s 9))
  (set! limit (- 300 s)))

(define (sum [w : (& World)])
  (:cold) : i64
  (let
    [h : i64 0]
    (for [i (iterator.range 0 8)]
      (set! h (mix h (array-ref w.ints i)))
      (set! h (mix h (cast (array-ref w.bytes i) : i64))))
    (for [i (iterator.range 0 4)]
      (set! h (mix h (array-ref w.boxes i).a))
      (set! h (mix h (array-ref w.boxes i).b))
      (set! h (mix h (array-ref w.boxes i).c))
      (set! h (mix h (cast (* (array-ref w.reals i) 8.0) : i64))))
    h))

(define (main) : i64
  (let
    [bad : i64 0]
    (+= bad (check "load-pair" held-load-pair alone-load-pair))
    (+= bad (check "const-div" held-const-div alone-const-div))
    (+= bad (check "dynamic-div" held-dynamic-div alone-dynamic-div))
    (+= bad (check "shifts" held-shifts alone-shifts))
    (+= bad (check "update" held-update alone-update))
    (+= bad (check "load-branch" held-load-branch alone-load-branch))
    (+= bad (check "copies" held-copies alone-copies))
    (+= bad (check "indirect" held-indirect alone-indirect))
    (+= bad (check "global-pairs" held-global-pairs alone-global-pairs))
    (+= bad (check "edges" held-edges alone-edges))
    (+= bad (check "pair-edges" held-pair-edges alone-pair-edges))
    (+= bad (check "bytes" held-bytes alone-bytes))
    (+= bad (check "floats" held-floats alone-floats))
    (+= bad (check "switch" held-switch alone-switch))
    (+= bad (check "allocate" held-allocate alone-allocate))
    (+= bad (check "globals" held-globals alone-globals))
    (+= bad (check "widths" held-widths alone-widths))
    (+= bad (check "select" held-select alone-select))
    (+= bad (check "offsets" held-offsets alone-offsets))
    (+= bad (check "unary" held-unary alone-unary))
    (+= bad (check "cpuid" held-cpuid alone-cpuid))
    (+= bad (check "raw-offsets" held-raw-offsets alone-raw-offsets))
    (io.println "{} differ" bad)
    bad))