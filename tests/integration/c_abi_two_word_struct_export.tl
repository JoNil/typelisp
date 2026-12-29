;; #11727: the program calls its own C exports through the C ABI, so it checks both
;; sides of the placement of a two-word struct in every backend mode without a C
;; compiler. `c_abi_two_word_struct_args.tl` checks more calls against C.
(defstruct Ints
  (:repr c)
  (a i64)
  (b i64))

(defstruct IntFloat
  (:repr c)
  (i i64)
  (f f64))

(defstruct Floats
  (:repr c)
  (a f64)
  (b f64))

(define (add [digits : i64] [digit : i64]) : i64
  (+ (* 10 digits) digit))

;; One integer register is left: `p` goes on the stack and `f` takes it.
(define (ints
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [p : Ints]
  [f : i64])
  (:export-symbol "tl_two_word_ints") : i64
  (add (add (add (add (add (add (add a b) c) d) e) p.a) p.b) f))

;; No integer register is left: the double in `x` goes on the stack too.
(define (mixed
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [x : IntFloat]
  [g : f64])
  (:export-symbol "tl_two_word_mixed") : i64
  (add
    (add (add (add (add (add (add (add a b) c) d) e) f) x.i) (cast x.f : i64))
    (cast g : i64)))

;; One vector register is left for `h`. The result takes two registers.
(define (floats
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]
  [x : Floats]
  [h : f64])
  (:export-symbol "tl_two_word_floats") : Ints
  (Ints
    (add
      (add (add (cast a : i64) (cast b : i64)) (cast c : i64))
      (cast d : i64))
    (add
      (add
        (add
          (add (add (cast e : i64) (cast f : i64)) (cast g : i64))
          (cast x.a : i64))
        (cast x.b : i64))
      (cast h : i64))))

;; The address of each C entry.
(unsafe
  (extern sym-ints (:symbol "tl_two_word_ints") : u8))

(unsafe
  (extern sym-mixed (:symbol "tl_two_word_mixed") : u8))

(unsafe
  (extern sym-floats (:symbol "tl_two_word_floats") : u8))

(define (call-ints
  [fn : (CFunc non-null (-> i64 i64 i64 i64 i64 Ints i64 i64))]
  [f : i64]
  [p : Ints]
  [a : i64])
  (:cold) : i64
  (fn a 2 3 4 5 p f))

(define (call-mixed
  [fn : (CFunc non-null (-> i64 i64 i64 i64 i64 i64 IntFloat f64 i64))]
  [g : f64]
  [x : IntFloat]
  [f : i64]
  [a : i64])
  (:cold) : i64
  (fn a 2 3 4 5 f x g))

(define (call-floats
  [fn : (CFunc non-null (-> f64 f64 f64 f64 f64 f64 f64 Floats f64 Ints))]
  [h : f64]
  [x : Floats]
  [a : f64])
  (:cold) : i64
  (let
    [r : Ints (fn a 2.0 3.0 4.0 5.0 6.0 7.0 x h)]
    (+ (* r.a 1000000) r.b)))

(define (main) : i64
  (unsafe
    (let
      [a-ints : u64 (ptr->int (ptr-addr-of sym-ints))]
      [c-ints : (CFunc non-null (-> i64 i64 i64 i64 i64 Ints i64 i64))
        (ptr-read
          (ptr-cast
            (ptr-addr-of a-ints)
            : (Ptr (CFunc non-null (-> i64 i64 i64 i64 i64 Ints i64 i64)))))]
      [a-mixed : u64 (ptr->int (ptr-addr-of sym-mixed))]
      [c-mixed : (CFunc non-null (-> i64 i64 i64 i64 i64 i64 IntFloat f64 i64))
        (ptr-read
          (ptr-cast
            (ptr-addr-of a-mixed)
            : (Ptr
              (CFunc non-null (-> i64 i64 i64 i64 i64 i64 IntFloat f64 i64)))))]
      [a-floats : u64 (ptr->int (ptr-addr-of sym-floats))]
      [c-floats : (CFunc
        non-null
        (-> f64 f64 f64 f64 f64 f64 f64 Floats f64 Ints))
        (ptr-read
          (ptr-cast
            (ptr-addr-of a-floats)
            : (Ptr
              (CFunc non-null (-> f64 f64 f64 f64 f64 f64 f64 Floats f64 Ints)))))]
      (cond
        [(!= (call-ints c-ints 8 (Ints 6 7) 1) 12345678) 1]
        [(!= (call-mixed c-mixed 9.0 (IntFloat 7 8.0) 6 1) 123456789) 2]
        [(!= (call-floats c-floats 1.0 (Floats 8.0 9.0) 1.0) 1234567891) 3]
        [else 42]))))