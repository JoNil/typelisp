;; All 8 public `stdlib.atomic` operations used as first-class function values:
;; local lets, higher-order cold callees, structs, fixed arrays, closure
;; captures, global initializers, and cross-module alias/star imports (#13157).
(import stdlib.atomic)
(import star_user)
(import alias_user)

(defstruct Ops64
  (load (-> (& atomic.AtomicI64Buffer) i64 i64))
  (store (-> (& atomic.AtomicI64Buffer) i64 i64 unit))
  (add (-> (& atomic.AtomicI64Buffer) i64 i64 unit))
  (fetch-add (-> (& atomic.AtomicI64Buffer) i64 i64 i64)))

(defstruct Ops32
  (load (-> (& atomic.AtomicI32Buffer) i64 i32))
  (store (-> (& atomic.AtomicI32Buffer) i64 i32 unit))
  (add (-> (& atomic.AtomicI32Buffer) i64 i32 unit))
  (fetch-add (-> (& atomic.AtomicI32Buffer) i64 i32 i32)))

(define g-load64
  atomic.atomic-i64-load)
(define g-store64
  atomic.atomic-i64-store!)
(define g-add64
  atomic.atomic-i64-add!)
(define g-fa64
  atomic.atomic-i64-fetch-add!)
(define g-load32
  atomic.atomic-i32-load)
(define g-store32
  atomic.atomic-i32-store!)
(define g-add32
  atomic.atomic-i32-add!)
(define g-fa32
  atomic.atomic-i32-fetch-add!)
(define g-ops64
  (Ops64
    atomic.atomic-i64-load
    atomic.atomic-i64-store!
    atomic.atomic-i64-add!
    atomic.atomic-i64-fetch-add!))
(define g-ops32
  (Ops32
    atomic.atomic-i32-load
    atomic.atomic-i32-store!
    atomic.atomic-i32-add!
    atomic.atomic-i32-fetch-add!))
(define g-arr64
  (array atomic.atomic-i64-store! atomic.atomic-i64-add!))
(define g-arr32
  (array atomic.atomic-i32-store! atomic.atomic-i32-add!))

(define (use-load64
  [f : (-> (& atomic.AtomicI64Buffer) i64 i64)]
  [b : (& atomic.AtomicI64Buffer)]
  [i : i64])
  (:cold) : i64
  (f b i))

(define (use-upd64
  [f : (-> (& atomic.AtomicI64Buffer) i64 i64 unit)]
  [b : (& atomic.AtomicI64Buffer)]
  [i : i64]
  [v : i64])
  (:cold) : unit
  (f b i v))

(define (use-fa64
  [f : (-> (& atomic.AtomicI64Buffer) i64 i64 i64)]
  [b : (& atomic.AtomicI64Buffer)]
  [i : i64]
  [d : i64])
  (:cold) : i64
  (f b i d))

(define (use-load32
  [f : (-> (& atomic.AtomicI32Buffer) i64 i32)]
  [b : (& atomic.AtomicI32Buffer)]
  [i : i64])
  (:cold) : i32
  (f b i))

(define (use-upd32
  [f : (-> (& atomic.AtomicI32Buffer) i64 i32 unit)]
  [b : (& atomic.AtomicI32Buffer)]
  [i : i64]
  [v : i32])
  (:cold) : unit
  (f b i v))

(define (use-fa32
  [f : (-> (& atomic.AtomicI32Buffer) i64 i32 i32)]
  [b : (& atomic.AtomicI32Buffer)]
  [i : i64]
  [d : i32])
  (:cold) : i32
  (f b i d))

(define (through64 [ops : Ops64] [b : (& atomic.AtomicI64Buffer)])
  (:cold) : i64
  (ops.store b 0 100)
  (ops.add b 0 23)
  (let
    [prev : i64 (ops.fetch-add b 0 7)]
    (+ prev (ops.load b 0))))

(define (through32 [ops : Ops32] [b : (& atomic.AtomicI32Buffer)])
  (:cold) : i32
  (ops.store b 0 (cast -10 : i32))
  (ops.add b 0 (cast 4 : i32))
  (let
    [prev : i32 (ops.fetch-add b 0 (cast 9 : i32))]
    (+ prev (ops.load b 0))))

(define (nested64)
  (:cold) : (-> (& atomic.AtomicI64Buffer) i64 i64)
  (lambda ([b : (& atomic.AtomicI64Buffer)] [i : i64]) : i64
    (use-load64 atomic.atomic-i64-load b i)))

(define (nested32)
  (:cold) : (-> (& atomic.AtomicI32Buffer) i64 i32)
  (lambda ([b : (& atomic.AtomicI32Buffer)] [i : i64]) : i32
    (use-load32 atomic.atomic-i32-load b i)))

(define (main) : i64
  (let
    [b64 : atomic.AtomicI64Buffer (atomic.i64-buffer 4)]
    [b32 : atomic.AtomicI32Buffer (atomic.i32-buffer 4)]
    [l64 : (-> (& atomic.AtomicI64Buffer) i64 i64) atomic.atomic-i64-load]
    [s64 : (-> (& atomic.AtomicI64Buffer) i64 i64 unit)
      atomic.atomic-i64-store!]
    [a64 : (-> (& atomic.AtomicI64Buffer) i64 i64 unit) atomic.atomic-i64-add!]
    [f64 : (-> (& atomic.AtomicI64Buffer) i64 i64 i64)
      atomic.atomic-i64-fetch-add!]
    [l32 : (-> (& atomic.AtomicI32Buffer) i64 i32) atomic.atomic-i32-load]
    [s32 : (-> (& atomic.AtomicI32Buffer) i64 i32 unit)
      atomic.atomic-i32-store!]
    [a32 : (-> (& atomic.AtomicI32Buffer) i64 i32 unit) atomic.atomic-i32-add!]
    [f32 : (-> (& atomic.AtomicI32Buffer) i64 i32 i32)
      atomic.atomic-i32-fetch-add!]
    [cap64 : (-> (& atomic.AtomicI64Buffer) i64 i64)
      (lambda ([b : (& atomic.AtomicI64Buffer)] [i : i64]) : i64
        (l64 b i))]
    [cap32 : (-> (& atomic.AtomicI32Buffer) i64 i32)
      (lambda ([b : (& atomic.AtomicI32Buffer)] [i : i64]) : i32
        (l32 b i))]
    (s64 (& b64) 0 10)
    (a64 (& b64) 0 5)
    (use-upd64 atomic.atomic-i64-store! (& b64) 1 9223372036854775000)
    (use-upd64 atomic.atomic-i64-add! (& b64) 1 7)
    (s32 (& b32) 0 (cast -20 : i32))
    (a32 (& b32) 0 (cast 5 : i32))
    (use-upd32 atomic.atomic-i32-store! (& b32) 1 (cast 50 : i32))
    (use-upd32 atomic.atomic-i32-add! (& b32) 1 (cast -8 : i32))
    (g-store64 (& b64) 3 100)
    (g-add64 (& b64) 3 5)
    (g-store32 (& b32) 3 (cast 10 : i32))
    (g-add32 (& b32) 3 (cast 2 : i32))
    ((array-ref g-arr64 0) (& b64) 2 7)
    ((array-ref g-arr64 1) (& b64) 2 3)
    ((array-ref g-arr32 0) (& b32) 2 (cast 8 : i32))
    ((array-ref g-arr32 1) (& b32) 2 (cast 1 : i32))
    (cond
      [(!= (f64 (& b64) 0 2) 15) 1]
      [(!= (cap64 (& b64) 0) 17) 2]
      [(!= (use-load64 atomic.atomic-i64-load (& b64) 0) 17) 3]
      [(!=
          (use-fa64 atomic.atomic-i64-fetch-add! (& b64) 1 3)
          9223372036854775007)
        4]
      [(!= ((nested64) (& b64) 1) 9223372036854775010) 5]
      [(!= (g-fa64 (& b64) 3 4) 105) 6]
      [(!= (g-load64 (& b64) 3) 109) 7]
      [(!= (g-load64 (& b64) 2) 10) 8]
      [(!= (f32 (& b32) 0 (cast 3 : i32)) (cast -15 : i32)) 9]
      [(!= (cap32 (& b32) 0) (cast -12 : i32)) 10]
      [(!= (use-load32 atomic.atomic-i32-load (& b32) 0) (cast -12 : i32)) 11]
      [(!=
          (use-fa32 atomic.atomic-i32-fetch-add! (& b32) 1 (cast 5 : i32))
          (cast 42 : i32))
        12]
      [(!= ((nested32) (& b32) 1) (cast 47 : i32)) 13]
      [(!= (g-fa32 (& b32) 3 (cast 6 : i32)) (cast 12 : i32)) 14]
      [(!= (g-load32 (& b32) 3) (cast 18 : i32)) 15]
      [(!= (g-load32 (& b32) 2) (cast 9 : i32)) 16]
      [(!= (through64 g-ops64 (& b64)) 253) 17]
      [(!=
          (through64
            (Ops64
              atomic.atomic-i64-load
              atomic.atomic-i64-store!
              atomic.atomic-i64-add!
              atomic.atomic-i64-fetch-add!)
            (& b64))
          253)
        18]
      [(!= (through32 g-ops32 (& b32)) (cast -3 : i32)) 19]
      [(!=
          (through32
            (Ops32
              atomic.atomic-i32-load
              atomic.atomic-i32-store!
              atomic.atomic-i32-add!
              atomic.atomic-i32-fetch-add!)
            (& b32))
          (cast -3 : i32))
        20]
      [(!= (star_user.run-star (& b64) (& b32)) 1) 21]
      [(!= (alias_user.run-alias (& b64) (& b32)) 1) 22]
      [else 42])))