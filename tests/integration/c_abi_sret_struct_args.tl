;; #11725: a C call that returns a large struct passes the hidden result pointer
;; first, so its arguments sit one place after the declared parameters. A large
;; by-value struct must still be passed as its bytes, whatever holds it: a
;; literal, a `let` binding, or a parameter used by two calls. A struct in one
;; register must survive the move to the next one.
;; C side: benchmarks/c_abi_sret_struct_args/baseline.c.
(defstruct Words24
  (:repr c)
  (a i64)
  (b i64)
  (c i64))

(defstruct Words16
  (:repr c)
  (a i64)
  (b i64))

(defstruct Words8
  (:repr c)
  (a i64))

(defstruct Mixed16
  (:repr c)
  (d f64)
  (w i64))

(defstruct Holder
  (before i64)
  (words Words24)
  (after i64))

(unsafe
  (extern (scale [k : i64] [t : Words24]) : Words24 (:symbol "tl_cabi_sret_scale")))

(unsafe
  (extern (clobber [k : i64] [t : Words24]) : Words24 (:symbol "tl_cabi_sret_clobber")))

(unsafe
  (extern (words8 [a : Words8] [b : i64] [c : Words8]) : Words24 (:symbol "tl_cabi_sret_words8")))

(unsafe
  (extern scale-ptr (:symbol "tl_cabi_sret_scale_ptr") : (CFunc
    non-null
    (-> i64 Words24 Words24))))

(unsafe
  (extern (mixed
    [a : Words24]
    [b : f64]
    [c : Words16]
    [d : f32]
    [e : Words24]
    [f : Mixed16]
    [g : i64]
    [h : i64]
    [i : i64]) : Words24 (:symbol "tl_cabi_sret_mixed")))

;; 123 * k when the bytes arrived in order.
(define (digits [r : (& Words24)]) : i64
  (+ (* 100 r.a) (+ (* 10 r.b) r.c)))

(define (call-literal [k : i64])
  (:cold) : i64
  (let
    [r : Words24
      (let
        [t (Words24 1 2 3)]
        (unsafe
          (scale k t)))]
    (digits (& r))))

(define (call-let)
  (:cold) : i64
  (let
    [x : Words24 (Words24 1 2 3)]
    [r : Words24
      (unsafe
        (scale 5 x))]
    (digits (& r))))

(define (call-twice [k : i64] [x : Words24]) : i64
  (let
    [r : Words24
      (unsafe
        (scale k x))]
    [q : Words24
      (unsafe
        (scale k x))]
    (+ (digits (& r)) (digits (& q)))))

(define (call-twice-inlined)
  (:cold) : i64
  (call-twice 5 (Words24 1 2 3)))

;; The callee may write to its copy, so neither the second call nor `x` sees it.
(define (call-clobber [k : i64] [x : Words24])
  (:cold) : i64
  (let
    [r : Words24
      (unsafe
        (clobber k x))]
    [q : Words24
      (unsafe
        (clobber k x))]
    (+ (digits (& r)) (+ (digits (& q)) (digits (& x))))))

(define (call-pointer [f : (CFunc non-null (-> i64 Words24 Words24))] [k : i64])
  (:cold) : i64
  (let
    [r : Words24 (f k (Words24 1 2 3))]
    (digits (& r))))

(define (call-extern-pointer [k : i64])
  (:cold) : i64
  (let
    [r : Words24
      ((unsafe
          scale-ptr)
        k
        (Words24 1 2 3))]
    (digits (& r))))

;; The result goes straight into a field of a live struct.
(define (call-into-field [h : (&mut Holder)] [x : Words24])
  (:cold) : unit
  (set!
    h.words
    (unsafe
      (scale 5 x))))

(define (field-digits)
  (:cold) : i64
  (let
    [h : Holder
      (Holder
        1
        (let
          [t (Words24 1 2 3)]
          (unsafe
            (scale 2 t)))
        2)]
    [built : i64 (digits (& h.words))]
    (call-into-field (&mut h) (Words24 1 2 3))
    (+ built (+ (digits (& h.words)) (+ h.before h.after)))))

;; Every argument class, so a one-place shift also moves a register argument.
(define (call-mixed [k : i64] [b : f64])
  (:cold) : i64
  (let
    [r : Words24
      (let
        [a (Words24 1 2 k)]
        [c (Words16 4 5)]
        [d : f32 (cast (+ b 1.0) : f32)]
        [e (Words24 6 7 8)]
        [f (Mixed16 (+ b 2.0) 9)]
        (unsafe
          (mixed a b c d e f 10 11 12)))]
    (digits (& r))))

;; The parameters arrive in the registers that the arguments before them need.
(define (call-words8 [a : Words8] [b : i64] [c : Words8])
  (:cold) : i64
  (let
    [r : Words24
      (unsafe
        (words8 a b c))]
    (+ (digits (& r)) a.a)))

(define (main) : i64
  (cond
    [(!= (call-literal 5) 615) 1]
    [(!= (call-let) 615) 2]
    [(!= (call-twice-inlined) 1230) 3]
    [(!= (call-clobber 5 (Words24 1 2 3)) 1353) 4]
    [(!=
        (call-pointer
          (unsafe
            scale-ptr)
          5)
        615)
      5]
    [(!= (call-extern-pointer 5) 615) 6]
    [(!= (field-digits) 864) 7]
    [(!= (call-mixed 3 2.5) 77) 8]
    [(!= (call-words8 (Words8 1) 2 (Words8 3)) 124) 9]
    [else 42]))