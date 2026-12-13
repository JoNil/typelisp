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

(extern (f1-int [x : F1]) : i64 (:symbol "tl_cabi_f1_int"))
(extern (wrap-int [x : Wrap]) : i64 (:symbol "tl_cabi_f1_wrap_int"))
(extern (array-int [x : Array1]) : i64 (:symbol "tl_cabi_f1_array_int"))
(extern (pair32-int [x : Pair32]) : i64 (:symbol "tl_cabi_f1_pair32_int"))
(extern (two [x : F1] [i : i64] [e : f64] [y : F1]) : i64 (:symbol "tl_cabi_f1_two"))
(extern (next [x : F1]) : F1 (:symbol "tl_cabi_f1_next"))
(extern (pair32-next [x : Pair32]) : Pair32 (:symbol "tl_cabi_f1_pair32_next"))
(extern int-ptr (:symbol "tl_cabi_f1_int_ptr") : (CFunc non-null (-> F1 i64)))
(extern next-ptr (:symbol "tl_cabi_f1_next_ptr") : (CFunc non-null (-> F1 F1)))
(extern (call-export [d : f64]) : i64 (:symbol "tl_cabi_f1_call_export"))
(extern export-ptr (:symbol "tl_cabi_f1_export_ptr") : (CFunc
  non-null
  (-> F1 F1)))
(extern (call-back [callback : (CFunc non-null (-> F1 F1))] [d : f64]) : i64 (:symbol "tl_cabi_f1_call_back"))

(define (param [x : F1])
  (:cold) : i64
  (set! x.d (+ x.d 41.0))
  (f1-int x))

(define (looped [x : F1])
  (:cold) : i64
  (while (< x.d 42.0)
    (set! x.d (+ x.d 1.0)))
  (f1-int x))

(define (local)
  (:cold) : i64
  (let
    [x : F1 (F1 1.0)]
    (set! x.d 42.0)
    (f1-int x)))

(define (branch [x : F1] [go : bool])
  (:cold) : i64
  (when go (set! x.d 42.0))
  (f1-int x))

(define (pointer [x : F1])
  (:cold) : i64
  (set! x.d (+ x.d 40.0))
  (let
    [y : F1 (next-ptr x)]
    (set! y.d (+ y.d 0.0))
    (int-ptr y)))

(define (returned [x : F1])
  (:cold) : i64
  (let
    [y : F1 (next x)]
    (set! y.d (+ y.d 40.0))
    (f1-int y)))

(define (wrapped [x : Wrap])
  (:cold) : i64
  (set! x.inner.d (+ x.inner.d 41.0))
  (wrap-int x))

(define (wrapped-whole [x : Wrap] [y : F1])
  (:cold) : i64
  (set! y.d (+ y.d 41.0))
  (set! x.inner y)
  (wrap-int x))

(define (element [x : Array1] [i : i64])
  (:cold) : i64
  (set! (array-ref x.d i) (+ (array-ref x.d i) 41.0))
  (array-int x))

(define (pair32 [x : Pair32] [k : f32])
  (:cold) : i64
  (set! x.b (+ x.b k))
  (pair32-int x))

(define (pair32-returned [x : Pair32] [k : f32])
  (:cold) : i64
  (let
    [y : Pair32 (pair32-next x)]
    (set! y.a (+ y.a k))
    (pair32-int y)))

;; The first argument keeps the value from before the last argument's write.
(define (snapshot [x : F1])
  (:cold) : i64
  (two
    x
    2
    3.0
    (begin
      (set! x.d 4.0)
      x)))

(define (native-snapshot-callee [x : F1] [y : F1])
  (:cold) : i64
  (two x 2 3.0 y))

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
  (f1-int x))

;; Storage outside the variable holds the same f64 word.
(define (items [x : F1] [i : i64])
  (:cold) : i64
  (let
    [values : (Array F1 2) (array x x)]
    [sum : i64 0]
    (set! (array-ref values i) (F1 40.0))
    (set! (array-ref values i).d (+ (array-ref values i).d 1.0))
    (for [value values]
      (+= sum (f1-int value)))
    sum))

(define (boxed [x : F1])
  (:cold) : i64
  (let
    [cell : (Box F1) (box x)]
    [y : F1 (deref cell)]
    (set! y.d (+ y.d 40.0))
    (+ (f1-int (deref cell)) (f1-int y))))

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
      (f1-int x))))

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
      [(!= (call-export 1.0) 42) 16]
      [(!= (call-back export-ptr 1.0) 42) 17]
      [(!= (items (F1 1.0) 1) 42) 18]
      [(!= (boxed (F1 1.0)) 42) 19]
      [(!= (raw-pointer (F1 1.0)) 42) 20]
      [(!= (captured (F1 1.0)) 42) 21]
      [else 42])))