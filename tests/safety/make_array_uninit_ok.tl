;; Functional test for __tl_make-array-uninit:
;; - literal 0 and runtime 0 return null-pointer empty descriptors with zero alloc
;; - length expression is evaluated exactly once
;; - positive length supports full write + readback
;; - zero-sized element type succeeds without allocation
(define eval-count : i64
  0)

(define (counted-len [n : i64]) : i64
  (set! eval-count (+ eval-count 1))
  n)

(define (runtime-zero [x : i64]) : i64
  (- x x))

(define (main) : i64
  (let
    [lit0 : (__tl_dyn-array i64)
      (unsafe
        (__tl_make-array-uninit i64 0))]
    [rt0 : (__tl_dyn-array i64)
      (unsafe
        (__tl_make-array-uninit i64 (counted-len (runtime-zero 7))))]
    [pos : (__tl_dyn-array i64)
      (unsafe
        (__tl_make-array-uninit i64 (counted-len 3)))]
    [zst : (__tl_dyn-array unit)
      (unsafe
        (__tl_make-array-uninit unit (counted-len 5)))]
    (set! (array-ref pos 0) 10)
    (set! (array-ref pos 1) 12)
    (set! (array-ref pos 2) 20)
    (let
      [lit0-null? : bool
        (unsafe
          (ptr-null? (ptr-cast (__tl_array-data lit0) : (Ptr u8))))]
      [rt0-null? : bool
        (unsafe
          (ptr-null? (ptr-cast (__tl_array-data rt0) : (Ptr u8))))]
      [pos-nonnull? : bool
        (unsafe
          (not (ptr-null? (ptr-cast (__tl_array-data pos) : (Ptr u8)))))]
      [zst-null? : bool
        (unsafe
          (ptr-null? (ptr-cast (__tl_array-data zst) : (Ptr u8))))]
      (if (and
        (= (length lit0) 0)
        lit0-null?
        (= (length rt0) 0)
        rt0-null?
        (= (length pos) 3)
        pos-nonnull?
        (= (length zst) 5)
        zst-null?
        (= eval-count 3))
        (+ (array-ref pos 0) (+ (array-ref pos 1) (array-ref pos 2)))
        1))))