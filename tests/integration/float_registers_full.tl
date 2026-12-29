;; More floats at the same time than there are registers, so that all fourteen
;; allocatable XMM registers have one: XMM14 and XMM15 too. In a loop, across
;; calls, called from C with values in every callee-saved register, and beside
;; vectors, whose lowering has XMM14 and XMM15 for itself. Exits 42, or with the
;; number of the first wrong check. C side:
;; benchmarks/float_registers_full/baseline.c.
(import stdlib.iterator)

(unsafe
  (extern (c-hold [x : f64] [y : f64]) : i64 (:symbol "float_full_c_hold")))

(unsafe
  (extern (c-spread [x : f64]) : f64 (:symbol "float_full_c_spread")))

(define seen : i64
  0)

(define (opaque [x : i64])
  (:cold) : i64
  (set! seen (+ seen 1))
  (if (= seen -1)
    0
    x))

(define (wrap [x : f64]) : f64
  (- x (* 64.0 (cast (cast (/ x 64.0) : i64) : f64))))

;; Fourteen values that all change on every turn.
(define (turn [n : i64] [x : f64] [y : f64])
  (:cold) : i64
  (let
    [f0 : f64 (+ x 0.0)]
    [f1 : f64 (+ y 1.0)]
    [f2 : f64 (+ x 2.0)]
    [f3 : f64 (+ y 3.0)]
    [f4 : f64 (+ x 4.0)]
    [f5 : f64 (+ y 5.0)]
    [f6 : f64 (+ x 6.0)]
    [f7 : f64 (+ y 7.0)]
    [f8 : f64 (+ x 8.0)]
    [f9 : f64 (+ y 9.0)]
    [f10 : f64 (+ x 10.0)]
    [f11 : f64 (+ y 11.0)]
    [f12 : f64 (+ x 12.0)]
    [f13 : f64 (+ y 13.0)]
    (for [_t (iterator.range 0 n)]
      (set! f0 (wrap (+ f0 f5)))
      (set! f1 (wrap (- f2 f1)))
      (set! f2 (wrap (- f3 f2)))
      (set! f3 (wrap (+ f3 f8)))
      (set! f4 (wrap (- f5 f4)))
      (set! f5 (wrap (- f6 f5)))
      (set! f6 (wrap (+ f6 f11)))
      (set! f7 (wrap (- f8 f7)))
      (set! f8 (wrap (- f9 f8)))
      (set! f9 (wrap (+ f9 f0)))
      (set! f10 (wrap (- f11 f10)))
      (set! f11 (wrap (- f12 f11)))
      (set! f12 (wrap (+ f12 f3)))
      (set! f13 (wrap (- f0 f13))))
    (cast
      (+
        (* 1.0 f0)
        (* 2.0 f1)
        (* 3.0 f2)
        (* 5.0 f3)
        (* 7.0 f4)
        (* 11.0 f5)
        (* 13.0 f6)
        (* 17.0 f7)
        (* 19.0 f8)
        (* 23.0 f9)
        (* 29.0 f10)
        (* 31.0 f11)
        (* 37.0 f12)
        (* 41.0 f13))
      : i64)))

;; The same values live across two calls.
(define (across [x : f64] [y : f64])
  (:cold) : i64
  (let
    [f0 : f64 (+ x 0.0)]
    [f1 : f64 (+ y 1.0)]
    [f2 : f64 (+ x 2.0)]
    [f3 : f64 (+ y 3.0)]
    [f4 : f64 (+ x 4.0)]
    [f5 : f64 (+ y 5.0)]
    [f6 : f64 (+ x 6.0)]
    [f7 : f64 (+ y 7.0)]
    [f8 : f64 (+ x 8.0)]
    [f9 : f64 (+ y 9.0)]
    [f10 : f64 (+ x 10.0)]
    [f11 : f64 (+ y 11.0)]
    [f12 : f64 (+ x 12.0)]
    [f13 : f64 (+ y 13.0)]
    [r : f64
      (unsafe
        (c-spread x))]
    [s : f64
      (unsafe
        (c-spread y))]
    (cast
      (+
        (+
          (* 1.0 f0)
          (* 2.0 f1)
          (* 3.0 f2)
          (* 5.0 f3)
          (* 7.0 f4)
          (* 11.0 f5)
          (* 13.0 f6)
          (* 17.0 f7)
          (* 19.0 f8)
          (* 23.0 f9)
          (* 29.0 f10)
          (* 31.0 f11)
          (* 37.0 f12)
          (* 41.0 f13))
        r
        s)
      : i64)))

;; Entered from C, whose values are in the callee-saved registers.
(define (entered [x : f64] [y : f64])
  (:c-export "float_full_entered") : i64
  (+ (turn 3 x y) (across x y)))

;; Values of 32 bits that move to the next register on every turn.
(define (narrow [n : i64] [x : f64] [y : f64])
  (:cold) : i64
  (let
    [f0 : f32 (+ (cast x : f32) 0.0)]
    [f1 : f32 (+ (cast y : f32) 1.0)]
    [f2 : f32 (+ (cast x : f32) 2.0)]
    [f3 : f32 (+ (cast y : f32) 3.0)]
    [f4 : f32 (+ (cast x : f32) 4.0)]
    [f5 : f32 (+ (cast y : f32) 5.0)]
    [f6 : f32 (+ (cast x : f32) 6.0)]
    [f7 : f32 (+ (cast y : f32) 7.0)]
    [f8 : f32 (+ (cast x : f32) 8.0)]
    [f9 : f32 (+ (cast y : f32) 9.0)]
    [f10 : f32 (+ (cast x : f32) 10.0)]
    [f11 : f32 (+ (cast y : f32) 11.0)]
    [f12 : f32 (+ (cast x : f32) 12.0)]
    [f13 : f32 (+ (cast y : f32) 13.0)]
    (for [_t (iterator.range 0 n)]
      (let
        [first : f32 f0]
        (set! f0 (- f1 0.0))
        (set! f1 (- f2 1.0))
        (set! f2 (- f3 0.0))
        (set! f3 (- f4 1.0))
        (set! f4 (- f5 0.0))
        (set! f5 (- f6 1.0))
        (set! f6 (- f7 0.0))
        (set! f7 (- f8 1.0))
        (set! f8 (- f9 0.0))
        (set! f9 (- f10 1.0))
        (set! f10 (- f11 0.0))
        (set! f11 (- f12 1.0))
        (set! f12 (- f13 0.0))
        (set! f13 (- first 1.0))))
    (cast
      (+
        (* 1.0 f0)
        (* 2.0 f1)
        (* 3.0 f2)
        (* 5.0 f3)
        (* 7.0 f4)
        (* 11.0 f5)
        (* 13.0 f6)
        (* 17.0 f7)
        (* 19.0 f8)
        (* 23.0 f9)
        (* 29.0 f10)
        (* 31.0 f11)
        (* 37.0 f12)
        (* 41.0 f13))
      : i64)))

;; Floats beside vectors that need more registers than there are.
(define (beside
  [xs : (& (Slice f64))]
  [out : (&mut (Slice f64))]
  [x : f64]
  [y : f64])
  (:cold) : i64
  (let
    [f0 : f64 (+ x 0.0)]
    [f1 : f64 (+ y 1.0)]
    [f2 : f64 (+ x 2.0)]
    [f3 : f64 (+ y 3.0)]
    [f4 : f64 (+ x 4.0)]
    [f5 : f64 (+ y 5.0)]
    [f6 : f64 (+ x 6.0)]
    [f7 : f64 (+ y 7.0)]
    [f8 : f64 (+ x 8.0)]
    [f9 : f64 (+ y 9.0)]
    [f10 : f64 (+ x 10.0)]
    [f11 : f64 (+ y 11.0)]
    [f12 : f64 (+ x 12.0)]
    [f13 : f64 (+ y 13.0)]
    (foreach
      ([i : i64 0 13])
      (set!
        (array-ref out i)
        (+
          (* (+ (* (array-ref xs i) 1.0) f1) (+ (* (array-ref xs i) 13.0) f13))
          (+
            (*
              (+ (* (array-ref xs i) 2.0) f2)
              (+ (* (array-ref xs i) 12.0) f12))
            (+
              (*
                (+ (* (array-ref xs i) 3.0) f3)
                (+ (* (array-ref xs i) 11.0) f11))
              (+
                (*
                  (+ (* (array-ref xs i) 4.0) f4)
                  (+ (* (array-ref xs i) 10.0) f10))
                (+
                  (*
                    (+ (* (array-ref xs i) 5.0) f5)
                    (+ (* (array-ref xs i) 9.0) f9))
                  (+
                    (*
                      (+ (* (array-ref xs i) 6.0) f6)
                      (+ (* (array-ref xs i) 8.0) f8))
                    (+
                      (*
                        (+ (* (array-ref xs i) 7.0) f7)
                        (+ (* (array-ref xs i) 7.0) f7))
                      (+
                        (*
                          (+ (* (array-ref xs i) 8.0) f8)
                          (+ (* (array-ref xs i) 6.0) f6))
                        (+
                          (*
                            (+ (* (array-ref xs i) 9.0) f9)
                            (+ (* (array-ref xs i) 5.0) f5))
                          (+
                            (*
                              (+ (* (array-ref xs i) 10.0) f10)
                              (+ (* (array-ref xs i) 4.0) f4))
                            (+
                              (*
                                (+ (* (array-ref xs i) 11.0) f11)
                                (+ (* (array-ref xs i) 3.0) f3))
                              (+
                                (*
                                  (+ (* (array-ref xs i) 12.0) f12)
                                  (+ (* (array-ref xs i) 2.0) f2))
                                (+
                                  (*
                                    (+ (* (array-ref xs i) 13.0) f13)
                                    (+ (* (array-ref xs i) 1.0) f1))
                                  (* f0 (array-ref xs i)))))))))))))))))
    (let
      [total : f64 0.0]
      (for [i (iterator.range 0 13)]
        (set! total (+ total (* (cast (+ i 1) : f64) (array-ref out i)))))
      (cast
        (+
          total
          (+
            (* 1.0 f0)
            (* 2.0 f1)
            (* 3.0 f2)
            (* 5.0 f3)
            (* 7.0 f4)
            (* 11.0 f5)
            (* 13.0 f6)
            (* 17.0 f7)
            (* 19.0 f8)
            (* 23.0 f9)
            (* 29.0 f10)
            (* 31.0 f11)
            (* 37.0 f12)
            (* 41.0 f13)))
        : i64))))

(define (main) : i64
  (let
    [x : f64 (cast (opaque 3) : f64)]
    [y : f64 (cast (opaque 5) : f64)]
    [xs : (Array f64 13) (make-array f64 13)]
    [out : (Array f64 13) (make-array f64 13)]
    (for [i (iterator.range 0 13)]
      (set! (array-ref xs i) (cast (+ (% i 5) 1) : f64)))
    (cond
      [(!= (turn 7 x y) 5325) 1]
      [(!= (across x y) 2511) 2]
      [(!= (entered x y) 8749) 3]
      [(!=
          (unsafe
            (c-hold x y))
          874916368)
        4]
      [(!= (narrow 9 x y) 1176) 5]
      [(!= (beside (& xs) (&mut out) x y) 971613) 6]
      [else 42])))