;; Star-imported `stdlib.atomic` operations used as first-class function values.
(import stdlib.atomic.*)

(define (make-load64)
  (:cold) : (-> (& AtomicI64Buffer) i64 i64)
  atomic-i64-load)

(define (make-load32)
  (:cold) : (-> (& AtomicI32Buffer) i64 i32)
  atomic-i32-load)

(define (make-store64)
  (:cold) : (-> (& AtomicI64Buffer) i64 i64 unit)
  atomic-i64-store!)

(define (make-add64)
  (:cold) : (-> (& AtomicI64Buffer) i64 i64 unit)
  atomic-i64-add!)

(define (make-store32)
  (:cold) : (-> (& AtomicI32Buffer) i64 i32 unit)
  atomic-i32-store!)

(define (make-add32)
  (:cold) : (-> (& AtomicI32Buffer) i64 i32 unit)
  atomic-i32-add!)

(define (make-fa64)
  (:cold) : (-> (& AtomicI64Buffer) i64 i64 i64)
  atomic-i64-fetch-add!)

(define (make-fa32)
  (:cold) : (-> (& AtomicI32Buffer) i64 i32 i32)
  atomic-i32-fetch-add!)

(define (call-load64
  [f : (-> (& AtomicI64Buffer) i64 i64)]
  [b : (& AtomicI64Buffer)]
  [i : i64])
  (:cold) : i64
  (f b i))

(define (call-load32
  [f : (-> (& AtomicI32Buffer) i64 i32)]
  [b : (& AtomicI32Buffer)]
  [i : i64])
  (:cold) : i32
  (f b i))

(define (run-star [b64 : (& AtomicI64Buffer)] [b32 : (& AtomicI32Buffer)])
  (:cold) : i64
  (let
    [u64-ops : (Array (-> (& AtomicI64Buffer) i64 i64 unit) 2)
      (array atomic-i64-store! atomic-i64-add!)]
    [u32-ops : (Array (-> (& AtomicI32Buffer) i64 i32 unit) 2)
      (array atomic-i32-store! atomic-i32-add!)]
    [fa64 : (-> (& AtomicI64Buffer) i64 i64 i64) atomic-i64-fetch-add!]
    [fa32 : (-> (& AtomicI32Buffer) i64 i32 i32) atomic-i32-fetch-add!]
    [apply64 : (-> i64 i64)
      (lambda ([delta : i64]) : i64
        (fa64 b64 0 delta))]
    [apply32 : (-> i32 i32)
      (lambda ([delta : i32]) : i32
        (fa32 b32 0 delta))]
    [ms64 (make-store64)]
    [ma64 (make-add64)]
    [ml64 (make-load64)]
    [mf64 (make-fa64)]
    [ms32 (make-store32)]
    [ma32 (make-add32)]
    [ml32 (make-load32)]
    [mf32 (make-fa32)]
    ((array-ref u64-ops 0) b64 0 10)
    ((array-ref u64-ops 1) b64 0 5)
    ((array-ref u32-ops 0) b32 0 (cast 20 : i32))
    ((array-ref u32-ops 1) b32 0 (cast 7 : i32))
    (let
      [prev64 : i64 (apply64 3)]
      [prev32 : i32 (apply32 (cast 4 : i32))]
      (ms64 b64 1 11)
      (ma64 b64 1 2)
      (ms32 b32 1 (cast 13 : i32))
      (ma32 b32 1 (cast 3 : i32))
      (let
        [gp64 : i64 (mf64 b64 1 5)]
        [gp32 : i32 (mf32 b32 1 (cast 6 : i32))]
        (if (and
          (= prev64 15)
          (= (call-load64 atomic-i64-load b64 0) 18)
          (= (ml64 b64 0) 18)
          (= gp64 13)
          (= (ml64 b64 1) 18)
          (= prev32 (cast 27 : i32))
          (= (call-load32 atomic-i32-load b32 0) (cast 31 : i32))
          (= (ml32 b32 0) (cast 31 : i32))
          (= gp32 (cast 16 : i32))
          (= (ml32 b32 1) (cast 22 : i32)))
          1
          0)))))