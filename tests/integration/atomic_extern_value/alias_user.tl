;; Alias-imported `stdlib.atomic` operations used as first-class function values.
(import stdlib.atomic as at)

(define alias-load64
  at.atomic-i64-load)
(define alias-load32
  at.atomic-i32-load)

(define (make-load64)
  (:cold) : (-> (& at.AtomicI64Buffer) i64 i64)
  at.atomic-i64-load)

(define (make-load32)
  (:cold) : (-> (& at.AtomicI32Buffer) i64 i32)
  at.atomic-i32-load)

(define (make-fa64)
  (:cold) : (-> (& at.AtomicI64Buffer) i64 i64 i64)
  at.atomic-i64-fetch-add!)

(define (make-fa32)
  (:cold) : (-> (& at.AtomicI32Buffer) i64 i32 i32)
  at.atomic-i32-fetch-add!)

(define (run-alias
  [b64 : (& at.AtomicI64Buffer)]
  [b32 : (& at.AtomicI32Buffer)])
  (:cold) : i64
  (let
    [s64 : (-> (& at.AtomicI64Buffer) i64 i64 unit) at.atomic-i64-store!]
    [a64 : (-> (& at.AtomicI64Buffer) i64 i64 unit) at.atomic-i64-add!]
    [s32 : (-> (& at.AtomicI32Buffer) i64 i32 unit) at.atomic-i32-store!]
    [a32 : (-> (& at.AtomicI32Buffer) i64 i32 unit) at.atomic-i32-add!]
    [f64-op (make-fa64)]
    [f32-op (make-fa32)]
    [l64-op (make-load64)]
    [l32-op (make-load32)]
    (s64 b64 2 40)
    (a64 b64 2 2)
    (s32 b32 2 (cast -10 : i32))
    (a32 b32 2 (cast 3 : i32))
    (if (and
      (= (f64-op b64 2 8) 42)
      (= (l64-op b64 2) 50)
      (= (alias-load64 b64 2) 50)
      (= (f32-op b32 2 (cast 5 : i32)) (cast -7 : i32))
      (= (l32-op b32 2) (cast -2 : i32))
      (= (alias-load32 b32 2) (cast -2 : i32)))
      1
      0)))