;; #11756: a struct of one SSE word is carried as a bare f64. Changing its field
;; must keep the variable an f64, or C receives the value from before the
;; change. Exits 42, or the number of the first failed check.
(defstruct F1
  (:repr c)
  (d f64))

(defstruct Wrap
  (:repr c)
  (inner F1))

(defstruct Array1
  (:repr c)
  (d (Array f64 1)))

(defstruct Pair32
  (:repr c)
  (a f32)
  (b f32))

(unsafe
  (extern (f1-int [x : F1]) : i64 (:symbol "tl_cabi_f1_int")))

(unsafe
  (extern (wrap-int [x : Wrap]) : i64 (:symbol "tl_cabi_f1_wrap_int")))

(unsafe
  (extern (array-int [x : Array1]) : i64 (:symbol "tl_cabi_f1_array_int")))

(unsafe
  (extern (pair32-int [x : Pair32]) : i64 (:symbol "tl_cabi_f1_pair32_int")))

(unsafe
  (extern (two [x : F1] [i : i64] [e : f64] [y : F1]) : i64 (:symbol "tl_cabi_f1_two")))

(unsafe
  (extern (next [x : F1]) : F1 (:symbol "tl_cabi_f1_next")))

(unsafe
  (extern (pair32-next [x : Pair32]) : Pair32 (:symbol "tl_cabi_f1_pair32_next")))

(unsafe
  (extern int-ptr (:symbol "tl_cabi_f1_int_ptr") : (CFunc non-null (-> F1 i64))))

(unsafe
  (extern next-ptr (:symbol "tl_cabi_f1_next_ptr") : (CFunc non-null (-> F1 F1))))

(unsafe
  (extern extern-f1 (:symbol "tl_cabi_f1_extern") : F1))

(unsafe
  (extern extern-pair32 (:symbol "tl_cabi_f1_pair32_extern") : Pair32))

(unsafe
  (extern (call-export [d : f64]) : i64 (:symbol "tl_cabi_f1_call_export")))

(unsafe
  (extern export-ptr (:symbol "tl_cabi_f1_export_ptr") : (CFunc
    non-null
    (-> F1 F1))))

(unsafe
  (extern (call-back [callback : (CFunc non-null (-> F1 F1))] [d : f64]) : i64 (:symbol "tl_cabi_f1_call_back")))

(define (param [x : F1])
  (:cold) : i64
  (set! x.d (+ x.d 41.0))
  (unsafe
    (f1-int x)))

(define (looped [x : F1])
  (:cold) : i64
  (while (< x.d 42.0)
    (set! x.d (+ x.d 1.0)))
  (unsafe
    (f1-int x)))

(define (local)
  (:cold) : i64
  (let
    [x : F1 (F1 1.0)]
    (set! x.d 42.0)
    (unsafe
      (f1-int x))))

(define (branch [x : F1] [go : bool])
  (:cold) : i64
  (when go (set! x.d 42.0))
  (unsafe
    (f1-int x)))

(define (pointer [x : F1])
  (:cold) : i64
  (set! x.d (+ x.d 40.0))
  (let
    [y : F1
      ((unsafe
          next-ptr)
        x)]
    (set! y.d (+ y.d 0.0))
    ((unsafe
        int-ptr)
      y)))

(define (returned [x : F1])
  (:cold) : i64
  (let
    [y : F1
      (unsafe
        (next x))]
    (set! y.d (+ y.d 40.0))
    (unsafe
      (f1-int y))))

(define (wrapped [x : Wrap])
  (:cold) : i64
  (set! x.inner.d (+ x.inner.d 41.0))
  (unsafe
    (wrap-int x)))

(define (wrapped-whole [x : Wrap] [y : F1])
  (:cold) : i64
  (set! y.d (+ y.d 41.0))
  (set! x.inner y)
  (unsafe
    (wrap-int x)))

(define (element [x : Array1] [i : i64])
  (:cold) : i64
  (set! (array-ref x.d i) (+ (array-ref x.d i) 41.0))
  (unsafe
    (array-int x)))

(define (pair32 [x : Pair32] [k : f32])
  (:cold) : i64
  (set! x.b (+ x.b k))
  (unsafe
    (pair32-int x)))

(define (pair32-returned [x : Pair32] [k : f32])
  (:cold) : i64
  (let
    [y : Pair32
      (unsafe
        (pair32-next x))]
    (set! y.a (+ y.a k))
    (unsafe
      (pair32-int y))))

;; The first argument keeps the value from before the last argument's write.
(define (snapshot [x : F1])
  (:cold) : i64
  (let
    [x-arg x]
    [y
      (begin
        (set! x.d 4.0)
        x)]
    (unsafe
      (two x-arg 2 3.0 y))))

(define (native-snapshot-callee [x : F1] [y : F1])
  (:cold) : i64
  (unsafe
    (two x 2 3.0 y)))

(define (native-snapshot [x : F1])
  (:cold) : i64
  (native-snapshot-callee
    x
    (begin
      (set! x.d 4.0)
      x)))

(define (bump [x : (&mut F1)])
  (:cold) : unit
  (set! x.d (+ x.d 40.0)))

;; Borrowing the variable moves its later field stores through memory.
(define (borrowed [x : F1])
  (:cold) : i64
  (bump (&mut x))
  (set! x.d (+ x.d 1.0))
  (unsafe
    (f1-int x)))

;; Storage outside the variable holds the same f64 word.
(define (items [x : F1] [i : i64])
  (:cold) : i64
  (let
    [values : (Array F1 2) (array x x)]
    [sum : i64 0]
    (set! (array-ref values i) (F1 40.0))
    (set! (array-ref values i).d (+ (array-ref values i).d 1.0))
    (for [value values]
      (+=
        sum
        (unsafe
          (f1-int value))))
    sum))

(define (boxed [x : F1])
  (:cold) : i64
  (let
    [cell : (Box F1) (box x)]
    [y : F1 (deref cell)]
    (set! y.d (+ y.d 40.0))
    (+
      (let
        [x-arg (deref cell)]
        (unsafe
          (f1-int x-arg)))
      (unsafe
        (f1-int y)))))

(define (raw-pointer [x : F1])
  (:cold) : i64
  (unsafe
    (let
      [p : (MutPtr F1) (ptr-addr-of x)]
      (ptr-write! p (F1 2.0))
      (let
        [y : F1 (ptr-read p)]
        (set! y.d (+ y.d 38.0))
        (+ (f1-int x) (f1-int y))))))

(define (call-thunk [f : (-> i64)])
  (:cold) : i64
  (f))

(define (captured [x : F1])
  (:cold) : i64
  (set! x.d (+ x.d 41.0))
  (call-thunk
    (lambda () : i64
      (unsafe
        (f1-int x)))))

;; A global's startup value and every read of it are the same f64 word. Each
;; check calls C with another value first, so a register the read failed to set
;; holds that value.
(define first-global : F1
  (F1 1.0))
(define global : F1
  (F1 42.0))
(define global-pair32 : Pair32
  (Pair32 (cast 3.0 : f32) (cast 4.0 : f32)))

(define (global-direct)
  (:cold) : i64
  (let
    [x (F1 7.0)]
    (unsafe
      (f1-int x)))
  (unsafe
    (f1-int global)))

(define (global-pointer)
  (:cold) : i64
  (let
    [x (F1 7.0)]
    (unsafe
      (f1-int x)))
  ((unsafe
      int-ptr)
    global))

(define (global-bound)
  (:cold) : i64
  (let
    [x-arg (F1 7.0)]
    (unsafe
      (f1-int x-arg)))
  (match global
    [x
      (unsafe
        (f1-int x))]))

(define (global-scratch)
  (:cold) : i64
  (let
    [x (F1 7.0)]
    (unsafe
      (f1-int x)))
  (let
    [x (with-scratch global)]
    (unsafe
      (f1-int x))))

(define (global-two32)
  (:cold) : i64
  (let
    [x (F1 7.0)]
    (unsafe
      (f1-int x)))
  (unsafe
    (pair32-int global-pair32)))

;; The first argument keeps the value from before the last argument's write.
(define (global-snapshot)
  (:cold) : i64
  (let
    [x global]
    [y
      (begin
        (set! global (F1 4.0))
        global)]
    (unsafe
      (two x 2 3.0 y))))

(define (extern-direct)
  (:cold) : i64
  (let
    [x (F1 9.0)]
    (unsafe
      (f1-int x)))
  (unsafe
    (f1-int extern-f1)))

(define (extern-written)
  (:cold) : i64
  (let
    [value (F1 42.0)]
    (unsafe
      (set! extern-f1 value)))
  (let
    [x-arg (F1 9.0)]
    (unsafe
      (f1-int x-arg)))
  (let
    [x : F1
      (unsafe
        extern-f1)]
    (unsafe
      (f1-int x))))

(define (extern-two32)
  (:cold) : i64
  (let
    [x (F1 9.0)]
    (unsafe
      (f1-int x)))
  (unsafe
    (pair32-int extern-pair32)))

(define (exported [x : F1])
  (:export-symbol "tl_cabi_f1_export") : F1
  (set! x.d (+ x.d 41.0))
  x)

(define (main) : i64
  (let
    [one : f32 (cast 1.0 : f32)]
    [two32 : f32 (cast 2.0 : f32)]
    (cond
      [(!= (param (F1 1.0)) 42) 1]
      [(!= (looped (F1 1.0)) 42) 2]
      [(!= (local) 42) 3]
      [(!= (branch (F1 1.0) true) 42) 4]
      [(!= (branch (F1 7.0) false) 7) 5]
      [(!= (pointer (F1 1.0)) 42) 6]
      [(!= (returned (F1 1.0)) 42) 7]
      [(!= (wrapped (Wrap (F1 1.0))) 42) 8]
      [(!= (wrapped-whole (Wrap (F1 7.0)) (F1 1.0)) 42) 9]
      [(!= (element (Array1 (array 1.0)) 0) 42) 10]
      [(!= (pair32 (Pair32 one two32) two32) 104) 11]
      [(!= (pair32-returned (Pair32 one two32) two32) 403) 12]
      [(!= (snapshot (F1 1.0)) 1234) 13]
      [(!= (native-snapshot (F1 1.0)) 1234) 14]
      [(!= (borrowed (F1 1.0)) 42) 15]
      [(!=
          (unsafe
            (call-export 1.0))
          42)
        16]
      [(!=
          (unsafe
            (call-back export-ptr 1.0))
          42)
        17]
      [(!= (items (F1 1.0) 1) 42) 18]
      [(!= (boxed (F1 1.0)) 42) 19]
      [(!= (raw-pointer (F1 1.0)) 42) 20]
      [(!= (captured (F1 1.0)) 42) 21]
      [(!= (cast first-global.d : i64) 1) 22]
      [(!= (cast global.d : i64) 42) 23]
      [(!= (global-direct) 42) 24]
      [(!= (global-pointer) 42) 25]
      [(!= (global-bound) 42) 26]
      [(!= (global-scratch) 42) 27]
      [(!= (global-two32) 304) 28]
      [(!= (global-snapshot) 42234) 29]
      [(!= (extern-direct) 7) 30]
      [(!= (extern-written) 42) 31]
      [(!= (extern-two32) 102) 32]
      [else 42])))