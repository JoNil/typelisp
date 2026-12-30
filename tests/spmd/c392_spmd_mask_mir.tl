;; C392: SSE2 i64x2 masked `foreach` kernels and f32x4 div/sqrt/sub lower
;; through typed MIR at -O2 and match their scalar loops bit for bit:
;; - `bit_and(x, splat(1 << k)) == splat(c)` selects (the sign-bit plan at
;;   k = 0, 2 and 33, both polarities) with select-add/sub factoring;
;; - a plain i64 lane compare whose dwords differ in one half only;
;; - a 37-lane trip whose odd tail runs the scalar loop on SSE2 and masked
;;   accesses on AVX2, leaving the elements past the end untouched;
;; - packed `sqrtps`/`subps`/`mulps` over NaN lanes in both operands, where
;;   the left operand's payload wins, also with the result in the right
;;   operand's register.
;; Exits 42 on pass.
(import stdlib.math)

(define (mk-odd [a : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (foreach
    ([i : i64 0 37])
    (set!
      (array-ref out i)
      (if (= (bit-and (array-ref a i) 1) 1)
        (+ (array-ref a i) r)
        (- (array-ref a i) r)))))

(define (mk-zero [a : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (foreach
    ([i : i64 0 37])
    (set!
      (array-ref out i)
      (if (= (bit-and (array-ref a i) 4) 0)
        (- (array-ref a i) r)
        (+ (array-ref a i) r)))))

(define (mk-hi [a : (& (Slice i64))] [out : (&mut (Slice i64))] [r : i64]) : unit
  (foreach
    ([i : i64 0 37])
    (set!
      (array-ref out i)
      (if (= (bit-and (array-ref a i) 0x200000000) 0x200000000)
        (array-ref a i)
        r))))

(define (mk-eq
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [out : (&mut (Slice i64))]
  [r : i64]) : unit
  (foreach
    ([i : i64 0 37])
    (set!
      (array-ref out i)
      (if (= (array-ref a i) (array-ref b i))
        r
        (array-ref b i)))))

(define (vk-fsqrt
  [a : (& (Slice f32))]
  [b : (& (Slice f32))]
  [out : (&mut (Slice f32))]) : unit
  (foreach
    ([i : i64 0 36])
    (set! (array-ref out i) (- (math.f32-sqrt (array-ref a i)) (array-ref b i)))))

(define (vk-fsub
  [a : (& (Slice f32))]
  [b : (& (Slice f32))]
  [out : (&mut (Slice f32))]) : unit
  (foreach
    ([i : i64 0 36])
    (set!
      (array-ref out i)
      (- (array-ref a i) (* (array-ref a i) (array-ref b i))))))

(define (mask-want [k : i64] [x : i64] [y : i64]) : i64
  (cond
    [(= k 0)
      (if (= (bit-and x 1) 1)
        (+ x 5)
        (- x 5))]
    [(= k 1)
      (if (= (bit-and x 4) 0)
        (- x 5)
        (+ x 5))]
    [(= k 2)
      (if (= (bit-and x 0x200000000) 0x200000000)
        x
        5)]
    [else
      (if (= x y)
        5
        y)]))

(define (main) : i64
  (let
    [a : (Array i64 40) (make-array i64 40)]
    [b : (Array i64 40) (make-array i64 40)]
    [o : (Array i64 40) (make-array i64 40)]
    [fa : (Array f32 40) (make-array f32 40)]
    [fb : (Array f32 40) (make-array f32 40)]
    [fo : (Array f32 40) (make-array f32 40)]
    [bad : i64 0]
    [i : i64 0]
    [k : i64 0]
    (while (< i 40)
      (set! (array-ref a i) (- (* i 3000000017) 77))
      (set!
        (array-ref b i)
        (cond
          [(= (% i 3) 0) (array-ref a i)]
          [(= (% i 3) 1) (+ (array-ref a i) 0x100000000)]
          [else (+ (array-ref a i) 1)]))
      (set! (array-ref fa i) (* (cast (+ i 1) : f32) (ann 0.75 : f32)))
      (set! (array-ref fb i) (- (cast i : f32) (ann 2.5 : f32)))
      (when
        (= (% i 5) 0)
        (set! (array-ref fa i) (math.f32-from-bits (cast 0x7fc0aaaa : u32)))
        (set! (array-ref fb i) (math.f32-from-bits (cast 0xffc05555 : u32))))
      (when
        (= (% i 7) 3)
        (set! (array-ref fb i) (math.f32-from-bits (cast 0x7fc01234 : u32))))
      (+= i 1))
    (while (< k 4)
      (set! i 0)
      (while (< i 40)
        (set! (array-ref o i) -555)
        (+= i 1))
      (cond
        [(= k 0) (mk-odd (& a) (&mut o) 5)]
        [(= k 1) (mk-zero (& a) (&mut o) 5)]
        [(= k 2) (mk-hi (& a) (&mut o) 5)]
        [else (mk-eq (& a) (& b) (&mut o) 5)])
      (set! i 0)
      (while (< i 40)
        (let
          [want : i64
            (if (>= i 37)
              -555
              (mask-want k (array-ref a i) (array-ref b i)))]
          (when (!= (array-ref o i) want) (set! bad (bit-or bad (shl 1 k)))))
        (+= i 1))
      (+= k 1))
    (vk-fsqrt (& fa) (& fb) (&mut fo))
    (set! i 0)
    (while (< i 36)
      (when
        (!=
          (math.f32-to-bits (array-ref fo i))
          (math.f32-to-bits
            (- (math.f32-sqrt (array-ref fa i)) (array-ref fb i))))
        (set! bad (bit-or bad 16)))
      (+= i 1))
    (vk-fsub (& fa) (& fb) (&mut fo))
    (set! i 0)
    (while (< i 36)
      (when
        (!=
          (math.f32-to-bits (array-ref fo i))
          (math.f32-to-bits
            (- (array-ref fa i) (* (array-ref fa i) (array-ref fb i)))))
        (set! bad (bit-or bad 32)))
      (+= i 1))
    (if (= bad 0)
      42
      bad)))