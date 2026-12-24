;; Globals that change between calls, passed as uniform arguments to the helpers: each
;; call has to take the value the global holds then.
;;
;; Helpers over f32 and f64 lanes, with lane masks as arguments and results: 4 of
;; them in an SSE2 register for f32. More vectors live across the calls than there
;; are registers, and each call takes one defined right before it, which stays in
;; a scratch register while the call reloads the others. The scalar calls of
;; `lane-*` in `run-*` are the model.
(define (mix-f32 [x : f32] [m : bool] [k : f32] [y : f32]) : f32
  (if m
    (+ (+ (* x k) (* y (cast 2.0 : f32))) (cast 1.0 : f32))
    (if (<= x y)
      (- (+ (* y k) x) (cast 4.0 : f32))
      (- (* x (cast 3.0 : f32)) (+ y k)))))

(define (above-f32 [y : f32] [k : f32] [x : f32]) : bool
  (>
    (+ (* x (cast 2.0 : f32)) (+ (* y k) (cast 1.0 : f32)))
    (- (* y y) (+ x k))))

(define (lane-f32 [x : f32] [y : f32] [k : f32]) : f32
  (let
    [v0 : f32 (+ (* x (cast 1.0 : f32)) (* y (cast 1.0 : f32)))]
    [v1 : f32 (+ (* x (cast 2.0 : f32)) (* y (cast 2.0 : f32)))]
    [v2 : f32 (+ (* x (cast 3.0 : f32)) (* y (cast 3.0 : f32)))]
    [v3 : f32 (+ (* x (cast 4.0 : f32)) (* y (cast 1.0 : f32)))]
    [v4 : f32 (+ (* x (cast 5.0 : f32)) (* y (cast 2.0 : f32)))]
    [v5 : f32 (+ (* x (cast 1.0 : f32)) (* y (cast 3.0 : f32)))]
    [v6 : f32 (+ (* x (cast 2.0 : f32)) (* y (cast 1.0 : f32)))]
    [v7 : f32 (+ (* x (cast 3.0 : f32)) (* y (cast 2.0 : f32)))]
    [v8 : f32 (+ (* x (cast 4.0 : f32)) (* y (cast 3.0 : f32)))]
    [v9 : f32 (+ (* x (cast 5.0 : f32)) (* y (cast 1.0 : f32)))]
    [v10 : f32 (+ (* x (cast 1.0 : f32)) (* y (cast 2.0 : f32)))]
    [v11 : f32 (+ (* x (cast 2.0 : f32)) (* y (cast 3.0 : f32)))]
    [v12 : f32 (+ (* x (cast 3.0 : f32)) (* y (cast 1.0 : f32)))]
    [v13 : f32 (+ (* x (cast 4.0 : f32)) (* y (cast 2.0 : f32)))]
    [v14 : f32 (+ (* x (cast 5.0 : f32)) (* y (cast 3.0 : f32)))]
    [v15 : f32 (+ (* x (cast 1.0 : f32)) (* y (cast 1.0 : f32)))]
    [m : bool (< v3 v4)]
    [n : bool (!= x y)]
    [r0 : f32 (mix-f32 v0 m k (- v1 v2))]
    [p : bool (above-f32 r0 k (+ v5 v6))]
    [r1 : f32 (mix-f32 v7 p k (- r0 v8))]
    [q : bool (above-f32 v9 k (- r1 v10))]
    [r2 : f32 (mix-f32 r1 n k (+ v11 r0))]
    [r3 : f32
      (mix-f32
        (if q
          r0
          r1)
        p
        k
        (- r2 v12))]
    (if m
      (+
        v15
        (-
          (+
            v13
            (-
              (+
                v11
                (-
                  (+
                    v9
                    (-
                      (+ v7 (- (+ v5 (- (+ v3 (- (+ v1 (- r3 v0)) v2)) v4)) v6))
                      v8))
                  v10))
              v12))
          v14))
      (if q
        (+ r3 v13)
        (- r2 v14)))))

(define g32 : f32
  0.0)
(define g64 : f64
  0.0)

(define (step2)
  (:cold) : unit
  (begin
    (set! g32 (cast 3 : f32))
    (set! g64 (cast 3 : f64))))

(define (fill-f32
  [out : (&mut (Slice f32))]
  [a : (& (Slice f32))]
  [b : (& (Slice f32))]
  [n : i64]
  [_k : f32]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (lane-f32 (array-ref a i) (array-ref b i) g32))))

(define (run-f32 [n : i64]) : i64
  (let
    [a (make-array f32 37)]
    [b (make-array f32 37)]
    [out (make-array f32 37)]
    [i : i64 0]
    (while (< i 37)
      (set! (array-ref a i) (cast (- (bit-and (* i 5) 15) 7) : f32))
      (set! (array-ref b i) (cast (- (bit-and (* i 11) 15) 6) : f32))
      (set! i (+ i 1)))
    (fill-f32 (&mut out) (& a) (& b) n (cast 3 : f32))
    (set! i 0)
    (while (< i n)
      (when
        (!=
          (array-ref out i)
          (lane-f32 (array-ref a i) (array-ref b i) (cast 3 : f32)))
        (return (+ 1 i)))
      (set! i (+ i 1)))
    (if (= (array-ref out n) (cast 0 : f32))
      0
      40)))

(define (mix-f64 [x : f64] [m : bool] [k : f64] [y : f64]) : f64
  (if m
    (+ (+ (* x k) (* y 2.0)) 1.0)
    (if (<= x y)
      (- (+ (* y k) x) 4.0)
      (- (* x 3.0) (+ y k)))))

(define (above-f64 [y : f64] [k : f64] [x : f64]) : bool
  (> (+ (* x 2.0) (+ (* y k) 1.0)) (- (* y y) (+ x k))))

(define (lane-f64 [x : f64] [y : f64] [k : f64]) : f64
  (let
    [v0 : f64 (+ (* x 1.0) (* y 1.0))]
    [v1 : f64 (+ (* x 2.0) (* y 2.0))]
    [v2 : f64 (+ (* x 3.0) (* y 3.0))]
    [v3 : f64 (+ (* x 4.0) (* y 1.0))]
    [v4 : f64 (+ (* x 5.0) (* y 2.0))]
    [v5 : f64 (+ (* x 1.0) (* y 3.0))]
    [v6 : f64 (+ (* x 2.0) (* y 1.0))]
    [v7 : f64 (+ (* x 3.0) (* y 2.0))]
    [v8 : f64 (+ (* x 4.0) (* y 3.0))]
    [v9 : f64 (+ (* x 5.0) (* y 1.0))]
    [v10 : f64 (+ (* x 1.0) (* y 2.0))]
    [v11 : f64 (+ (* x 2.0) (* y 3.0))]
    [v12 : f64 (+ (* x 3.0) (* y 1.0))]
    [v13 : f64 (+ (* x 4.0) (* y 2.0))]
    [v14 : f64 (+ (* x 5.0) (* y 3.0))]
    [v15 : f64 (+ (* x 1.0) (* y 1.0))]
    [m : bool (< v3 v4)]
    [n : bool (!= x y)]
    [r0 : f64 (mix-f64 v0 m k (- v1 v2))]
    [p : bool (above-f64 r0 k (+ v5 v6))]
    [r1 : f64 (mix-f64 v7 p k (- r0 v8))]
    [q : bool (above-f64 v9 k (- r1 v10))]
    [r2 : f64 (mix-f64 r1 n k (+ v11 r0))]
    [r3 : f64
      (mix-f64
        (if q
          r0
          r1)
        p
        k
        (- r2 v12))]
    (if m
      (+
        v15
        (-
          (+
            v13
            (-
              (+
                v11
                (-
                  (+
                    v9
                    (-
                      (+ v7 (- (+ v5 (- (+ v3 (- (+ v1 (- r3 v0)) v2)) v4)) v6))
                      v8))
                  v10))
              v12))
          v14))
      (if q
        (+ r3 v13)
        (- r2 v14)))))

(define (fill-f64
  [out : (&mut (Slice f64))]
  [a : (& (Slice f64))]
  [b : (& (Slice f64))]
  [n : i64]
  [_k : f64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (lane-f64 (array-ref a i) (array-ref b i) g64))))

(define (run-f64 [n : i64]) : i64
  (let
    [a (make-array f64 37)]
    [b (make-array f64 37)]
    [out (make-array f64 37)]
    [i : i64 0]
    (while (< i 37)
      (set! (array-ref a i) (cast (- (bit-and (* i 5) 15) 7) : f64))
      (set! (array-ref b i) (cast (- (bit-and (* i 11) 15) 6) : f64))
      (set! i (+ i 1)))
    (fill-f64 (&mut out) (& a) (& b) n (cast 3 : f64))
    (set! i 0)
    (while (< i n)
      (when
        (!=
          (array-ref out i)
          (lane-f64 (array-ref a i) (array-ref b i) (cast 3 : f64)))
        (return (+ 1 i)))
      (set! i (+ i 1)))
    (if (= (array-ref out n) (cast 0 : f64))
      0
      40)))

(define (main) : i64
  (let
    [_u : unit (step2)]
    [f : i64 (run-f32 35)]
    [d : i64 (run-f64 35)]
    (if (!= f 0)
      (+ 50 f)
      (if (!= d 0)
        (+ 100 d)
        42))))