;; Scalar mul-adds with more live values than registers, beside a vector loop
;; (C449): the operands and the result wait in registers and in the frame in
;; turn. Every value is a small integer, so one rounding or two give the same.
(import stdlib.math)

(define (fold64 [x : f64]) : f64
  (if (> (math.f64-abs x) (ann 40.0 : f64))
    3.0
    x))

(define (fused64 [a : (& (Slice f64))] [out : (&mut (Slice f64))])
  (:cold) : f64
  (let
    [v0 : f64 (+ (array-ref a 0) (cast 0 : f64))]
    [v1 : f64 (+ (array-ref a 1) (cast 1 : f64))]
    [v2 : f64 (+ (array-ref a 2) (cast 2 : f64))]
    [v3 : f64 (+ (array-ref a 3) (cast 3 : f64))]
    [v4 : f64 (+ (array-ref a 4) (cast 4 : f64))]
    [v5 : f64 (+ (array-ref a 5) (cast 5 : f64))]
    [v6 : f64 (+ (array-ref a 6) (cast 6 : f64))]
    [v7 : f64 (+ (array-ref a 7) (cast 7 : f64))]
    [v8 : f64 (+ (array-ref a 0) (cast 8 : f64))]
    [v9 : f64 (+ (array-ref a 1) (cast 9 : f64))]
    [v10 : f64 (+ (array-ref a 2) (cast 10 : f64))]
    [v11 : f64 (+ (array-ref a 3) (cast 11 : f64))]
    [v12 : f64 (+ (array-ref a 4) (cast 12 : f64))]
    [v13 : f64 (+ (array-ref a 5) (cast 13 : f64))]
    [v14 : f64 (+ (array-ref a 6) (cast 14 : f64))]
    [v15 : f64 (+ (array-ref a 7) (cast 15 : f64))]
    [v16 : f64 (+ (array-ref a 0) (cast 16 : f64))]
    [v17 : f64 (+ (array-ref a 1) (cast 17 : f64))]
    (foreach
      ([i : i64 0 8])
      (set! (array-ref out i) (* (array-ref a i) (array-ref a i))))
    (set! v15 (fold64 (math.f64-mul-add v3 v12 v17)))
    (set! v0 (fold64 (math.f64-mul-add v6 v8 v6)))
    (set! v4 (fold64 (math.f64-mul-add v2 v13 v14)))
    (set! v6 (fold64 (math.f64-mul-add v0 v2 v12)))
    (set! v0 (fold64 (math.f64-mul-add v2 (array-ref a 5) v3)))
    (set! v1 (fold64 (math.f64-mul-add v8 v7 v17)))
    (set! v6 (fold64 (math.f64-mul-add v2 (array-ref a 0) v14)))
    (set! v12 (fold64 (math.f64-mul-add v6 v9 v4)))
    (set! v17 (fold64 (math.f64-mul-add v13 v11 v16)))
    (set! v9 (fold64 (math.f64-mul-add v11 (array-ref a 7) v16)))
    (set! v5 (fold64 (math.f64-mul-add v1 (array-ref a 0) v7)))
    (set! v14 (fold64 (math.f64-mul-add v5 v6 v7)))
    (set! v1 (fold64 (math.f64-mul-add v8 v6 v7)))
    (set! v0 (fold64 (math.f64-mul-add v9 v3 v5)))
    (set! v9 (fold64 (math.f64-mul-add v7 v7 v7)))
    (set! v4 (fold64 (math.f64-mul-add v8 v13 v14)))
    (set! v9 (fold64 (math.f64-mul-add v11 (array-ref a 5) v8)))
    (set! v4 (fold64 (math.f64-mul-add v5 v9 v1)))
    (set! v4 (fold64 (math.f64-mul-add v1 v3 v3)))
    (set! v16 (fold64 (math.f64-mul-add v1 (array-ref a 5) v10)))
    (set! v0 (math.f64-mul-add v0 v3 v4))
    (set! v5 (fold64 (math.f64-mul-add v6 (array-ref a 5) v7)))
    (set! v8 (fold64 (math.f64-mul-add v9 (array-ref a 2) v8)))
    (set! v11 (math.f64-mul-add v12 v12 v12))
    (+
      (+
        (+
          (+
            (+
              (+
                (+
                  (+
                    (+
                      (+
                        (+
                          (+
                            (+
                              (+
                                (+
                                  (+
                                    (+
                                      (+ v0 (* v1 (cast 2 : f64)))
                                      (* v2 (cast 3 : f64)))
                                    (* v3 (cast 4 : f64)))
                                  (* v4 (cast 5 : f64)))
                                (* v5 (cast 6 : f64)))
                              (* v6 (cast 7 : f64)))
                            (* v7 (cast 8 : f64)))
                          (* v8 (cast 9 : f64)))
                        (* v9 (cast 10 : f64)))
                      (* v10 (cast 11 : f64)))
                    (* v11 (cast 12 : f64)))
                  (* v12 (cast 13 : f64)))
                (* v13 (cast 14 : f64)))
              (* v14 (cast 15 : f64)))
            (* v15 (cast 16 : f64)))
          (* v16 (cast 17 : f64)))
        (* v17 (cast 18 : f64)))
      (array-ref out 7))))

(define (plain64 [a : (& (Slice f64))] [out : (&mut (Slice f64))])
  (:cold) : f64
  (let
    [v0 : f64 (+ (array-ref a 0) (cast 0 : f64))]
    [v1 : f64 (+ (array-ref a 1) (cast 1 : f64))]
    [v2 : f64 (+ (array-ref a 2) (cast 2 : f64))]
    [v3 : f64 (+ (array-ref a 3) (cast 3 : f64))]
    [v4 : f64 (+ (array-ref a 4) (cast 4 : f64))]
    [v5 : f64 (+ (array-ref a 5) (cast 5 : f64))]
    [v6 : f64 (+ (array-ref a 6) (cast 6 : f64))]
    [v7 : f64 (+ (array-ref a 7) (cast 7 : f64))]
    [v8 : f64 (+ (array-ref a 0) (cast 8 : f64))]
    [v9 : f64 (+ (array-ref a 1) (cast 9 : f64))]
    [v10 : f64 (+ (array-ref a 2) (cast 10 : f64))]
    [v11 : f64 (+ (array-ref a 3) (cast 11 : f64))]
    [v12 : f64 (+ (array-ref a 4) (cast 12 : f64))]
    [v13 : f64 (+ (array-ref a 5) (cast 13 : f64))]
    [v14 : f64 (+ (array-ref a 6) (cast 14 : f64))]
    [v15 : f64 (+ (array-ref a 7) (cast 15 : f64))]
    [v16 : f64 (+ (array-ref a 0) (cast 16 : f64))]
    [v17 : f64 (+ (array-ref a 1) (cast 17 : f64))]
    (foreach
      ([i : i64 0 8])
      (set! (array-ref out i) (* (array-ref a i) (array-ref a i))))
    (set! v15 (fold64 (+ (* v3 v12) v17)))
    (set! v0 (fold64 (+ (* v6 v8) v6)))
    (set! v4 (fold64 (+ (* v2 v13) v14)))
    (set! v6 (fold64 (+ (* v0 v2) v12)))
    (set! v0 (fold64 (+ (* v2 (array-ref a 5)) v3)))
    (set! v1 (fold64 (+ (* v8 v7) v17)))
    (set! v6 (fold64 (+ (* v2 (array-ref a 0)) v14)))
    (set! v12 (fold64 (+ (* v6 v9) v4)))
    (set! v17 (fold64 (+ (* v13 v11) v16)))
    (set! v9 (fold64 (+ (* v11 (array-ref a 7)) v16)))
    (set! v5 (fold64 (+ (* v1 (array-ref a 0)) v7)))
    (set! v14 (fold64 (+ (* v5 v6) v7)))
    (set! v1 (fold64 (+ (* v8 v6) v7)))
    (set! v0 (fold64 (+ (* v9 v3) v5)))
    (set! v9 (fold64 (+ (* v7 v7) v7)))
    (set! v4 (fold64 (+ (* v8 v13) v14)))
    (set! v9 (fold64 (+ (* v11 (array-ref a 5)) v8)))
    (set! v4 (fold64 (+ (* v5 v9) v1)))
    (set! v4 (fold64 (+ (* v1 v3) v3)))
    (set! v16 (fold64 (+ (* v1 (array-ref a 5)) v10)))
    (set! v0 (+ (* v0 v3) v4))
    (set! v5 (+ (* v6 (array-ref a 5)) v7))
    (set! v8 (+ (* v9 (array-ref a 2)) v8))
    (set! v11 (+ (* v12 v12) v12))
    (+
      (+
        (+
          (+
            (+
              (+
                (+
                  (+
                    (+
                      (+
                        (+
                          (+
                            (+
                              (+
                                (+
                                  (+
                                    (+
                                      (+ v0 (* v1 (cast 2 : f64)))
                                      (* v2 (cast 3 : f64)))
                                    (* v3 (cast 4 : f64)))
                                  (* v4 (cast 5 : f64)))
                                (* v5 (cast 6 : f64)))
                              (* v6 (cast 7 : f64)))
                            (* v7 (cast 8 : f64)))
                          (* v8 (cast 9 : f64)))
                        (* v9 (cast 10 : f64)))
                      (* v10 (cast 11 : f64)))
                    (* v11 (cast 12 : f64)))
                  (* v12 (cast 13 : f64)))
                (* v13 (cast 14 : f64)))
              (* v14 (cast 15 : f64)))
            (* v15 (cast 16 : f64)))
          (* v16 (cast 17 : f64)))
        (* v17 (cast 18 : f64)))
      (array-ref out 7))))

(define (same64) : bool
  (let
    [a : (Array f64 8) (make-array f64 8)]
    [out : (Array f64 8) (make-array f64 8)]
    [i : i64 0]
    (while (< i 8)
      (set! (array-ref a i) (cast (- i 3) : f64))
      (set! i (+ i 1)))
    (=
      (fused64 (slice-view a 0 8) (slice-mut-view out 0 8))
      (plain64 (slice-view a 0 8) (slice-mut-view out 0 8)))))

(define (fold32 [x : f32]) : f32
  (if (> (math.f32-abs x) (ann 40.0 : f32))
    (ann 3.0 : f32)
    x))

(define (fused32 [a : (& (Slice f32))] [out : (&mut (Slice f32))])
  (:cold) : f32
  (let
    [v0 : f32 (+ (array-ref a 0) (cast 0 : f32))]
    [v1 : f32 (+ (array-ref a 1) (cast 1 : f32))]
    [v2 : f32 (+ (array-ref a 2) (cast 2 : f32))]
    [v3 : f32 (+ (array-ref a 3) (cast 3 : f32))]
    [v4 : f32 (+ (array-ref a 4) (cast 4 : f32))]
    [v5 : f32 (+ (array-ref a 5) (cast 5 : f32))]
    [v6 : f32 (+ (array-ref a 6) (cast 6 : f32))]
    [v7 : f32 (+ (array-ref a 7) (cast 7 : f32))]
    [v8 : f32 (+ (array-ref a 0) (cast 8 : f32))]
    [v9 : f32 (+ (array-ref a 1) (cast 9 : f32))]
    [v10 : f32 (+ (array-ref a 2) (cast 10 : f32))]
    [v11 : f32 (+ (array-ref a 3) (cast 11 : f32))]
    [v12 : f32 (+ (array-ref a 4) (cast 12 : f32))]
    [v13 : f32 (+ (array-ref a 5) (cast 13 : f32))]
    [v14 : f32 (+ (array-ref a 6) (cast 14 : f32))]
    [v15 : f32 (+ (array-ref a 7) (cast 15 : f32))]
    [v16 : f32 (+ (array-ref a 0) (cast 16 : f32))]
    [v17 : f32 (+ (array-ref a 1) (cast 17 : f32))]
    (foreach
      ([i : i64 0 8])
      (set! (array-ref out i) (* (array-ref a i) (array-ref a i))))
    (set! v2 (fold32 (math.f32-mul-add v6 v4 v9)))
    (set! v7 (fold32 (math.f32-mul-add v15 (array-ref a 0) v1)))
    (set! v3 (fold32 (math.f32-mul-add v10 v16 v10)))
    (set! v1 (fold32 (math.f32-mul-add v16 (array-ref a 7) v11)))
    (set! v0 (fold32 (math.f32-mul-add v17 v4 v16)))
    (set! v0 (fold32 (math.f32-mul-add v15 v6 v9)))
    (set! v6 (fold32 (math.f32-mul-add v14 v2 v10)))
    (set! v3 (fold32 (math.f32-mul-add v1 v16 v3)))
    (set! v5 (fold32 (math.f32-mul-add v14 (array-ref a 0) v13)))
    (set! v1 (fold32 (math.f32-mul-add v1 v17 v11)))
    (set! v7 (fold32 (math.f32-mul-add v5 v14 v9)))
    (set! v15 (fold32 (math.f32-mul-add v5 v17 v9)))
    (set! v2 (fold32 (math.f32-mul-add v1 v9 v7)))
    (set! v9 (fold32 (math.f32-mul-add v10 v2 v7)))
    (set! v12 (fold32 (math.f32-mul-add v9 v13 v2)))
    (set! v15 (fold32 (math.f32-mul-add v0 (array-ref a 5) v14)))
    (set! v5 (fold32 (math.f32-mul-add v2 v1 v4)))
    (set! v8 (fold32 (math.f32-mul-add v1 v17 v9)))
    (set! v4 (fold32 (math.f32-mul-add v12 v1 v6)))
    (set! v1 (fold32 (math.f32-mul-add v15 (array-ref a 0) v16)))
    (set! v0 (math.f32-mul-add v0 v3 v4))
    (set! v5 (fold32 (math.f32-mul-add v6 (array-ref a 5) v7)))
    (set! v8 (fold32 (math.f32-mul-add v9 (array-ref a 2) v8)))
    (set! v11 (math.f32-mul-add v12 v12 v12))
    (+
      (+
        (+
          (+
            (+
              (+
                (+
                  (+
                    (+
                      (+
                        (+
                          (+
                            (+
                              (+
                                (+
                                  (+
                                    (+
                                      (+ v0 (* v1 (cast 2 : f32)))
                                      (* v2 (cast 3 : f32)))
                                    (* v3 (cast 4 : f32)))
                                  (* v4 (cast 5 : f32)))
                                (* v5 (cast 6 : f32)))
                              (* v6 (cast 7 : f32)))
                            (* v7 (cast 8 : f32)))
                          (* v8 (cast 9 : f32)))
                        (* v9 (cast 10 : f32)))
                      (* v10 (cast 11 : f32)))
                    (* v11 (cast 12 : f32)))
                  (* v12 (cast 13 : f32)))
                (* v13 (cast 14 : f32)))
              (* v14 (cast 15 : f32)))
            (* v15 (cast 16 : f32)))
          (* v16 (cast 17 : f32)))
        (* v17 (cast 18 : f32)))
      (array-ref out 7))))

(define (plain32 [a : (& (Slice f32))] [out : (&mut (Slice f32))])
  (:cold) : f32
  (let
    [v0 : f32 (+ (array-ref a 0) (cast 0 : f32))]
    [v1 : f32 (+ (array-ref a 1) (cast 1 : f32))]
    [v2 : f32 (+ (array-ref a 2) (cast 2 : f32))]
    [v3 : f32 (+ (array-ref a 3) (cast 3 : f32))]
    [v4 : f32 (+ (array-ref a 4) (cast 4 : f32))]
    [v5 : f32 (+ (array-ref a 5) (cast 5 : f32))]
    [v6 : f32 (+ (array-ref a 6) (cast 6 : f32))]
    [v7 : f32 (+ (array-ref a 7) (cast 7 : f32))]
    [v8 : f32 (+ (array-ref a 0) (cast 8 : f32))]
    [v9 : f32 (+ (array-ref a 1) (cast 9 : f32))]
    [v10 : f32 (+ (array-ref a 2) (cast 10 : f32))]
    [v11 : f32 (+ (array-ref a 3) (cast 11 : f32))]
    [v12 : f32 (+ (array-ref a 4) (cast 12 : f32))]
    [v13 : f32 (+ (array-ref a 5) (cast 13 : f32))]
    [v14 : f32 (+ (array-ref a 6) (cast 14 : f32))]
    [v15 : f32 (+ (array-ref a 7) (cast 15 : f32))]
    [v16 : f32 (+ (array-ref a 0) (cast 16 : f32))]
    [v17 : f32 (+ (array-ref a 1) (cast 17 : f32))]
    (foreach
      ([i : i64 0 8])
      (set! (array-ref out i) (* (array-ref a i) (array-ref a i))))
    (set! v2 (fold32 (+ (* v6 v4) v9)))
    (set! v7 (fold32 (+ (* v15 (array-ref a 0)) v1)))
    (set! v3 (fold32 (+ (* v10 v16) v10)))
    (set! v1 (fold32 (+ (* v16 (array-ref a 7)) v11)))
    (set! v0 (fold32 (+ (* v17 v4) v16)))
    (set! v0 (fold32 (+ (* v15 v6) v9)))
    (set! v6 (fold32 (+ (* v14 v2) v10)))
    (set! v3 (fold32 (+ (* v1 v16) v3)))
    (set! v5 (fold32 (+ (* v14 (array-ref a 0)) v13)))
    (set! v1 (fold32 (+ (* v1 v17) v11)))
    (set! v7 (fold32 (+ (* v5 v14) v9)))
    (set! v15 (fold32 (+ (* v5 v17) v9)))
    (set! v2 (fold32 (+ (* v1 v9) v7)))
    (set! v9 (fold32 (+ (* v10 v2) v7)))
    (set! v12 (fold32 (+ (* v9 v13) v2)))
    (set! v15 (fold32 (+ (* v0 (array-ref a 5)) v14)))
    (set! v5 (fold32 (+ (* v2 v1) v4)))
    (set! v8 (fold32 (+ (* v1 v17) v9)))
    (set! v4 (fold32 (+ (* v12 v1) v6)))
    (set! v1 (fold32 (+ (* v15 (array-ref a 0)) v16)))
    (set! v0 (+ (* v0 v3) v4))
    (set! v5 (+ (* v6 (array-ref a 5)) v7))
    (set! v8 (+ (* v9 (array-ref a 2)) v8))
    (set! v11 (+ (* v12 v12) v12))
    (+
      (+
        (+
          (+
            (+
              (+
                (+
                  (+
                    (+
                      (+
                        (+
                          (+
                            (+
                              (+
                                (+
                                  (+
                                    (+
                                      (+ v0 (* v1 (cast 2 : f32)))
                                      (* v2 (cast 3 : f32)))
                                    (* v3 (cast 4 : f32)))
                                  (* v4 (cast 5 : f32)))
                                (* v5 (cast 6 : f32)))
                              (* v6 (cast 7 : f32)))
                            (* v7 (cast 8 : f32)))
                          (* v8 (cast 9 : f32)))
                        (* v9 (cast 10 : f32)))
                      (* v10 (cast 11 : f32)))
                    (* v11 (cast 12 : f32)))
                  (* v12 (cast 13 : f32)))
                (* v13 (cast 14 : f32)))
              (* v14 (cast 15 : f32)))
            (* v15 (cast 16 : f32)))
          (* v16 (cast 17 : f32)))
        (* v17 (cast 18 : f32)))
      (array-ref out 7))))

(define (same32) : bool
  (let
    [a : (Array f32 8) (make-array f32 8)]
    [out : (Array f32 8) (make-array f32 8)]
    [i : i64 0]
    (while (< i 8)
      (set! (array-ref a i) (cast (- i 3) : f32))
      (set! i (+ i 1)))
    (=
      (fused32 (slice-view a 0 8) (slice-mut-view out 0 8))
      (plain32 (slice-view a 0 8) (slice-mut-view out 0 8)))))

;; The accumulator is a factor, so the result takes a factor's register.
(define (horner [a : (& (Slice f64))] [x : f64])
  (:cold) : f64
  (let
    [acc : f64 1.0]
    [i : i64 0]
    (while (< i 8)
      (set! acc (math.f64-mul-add acc x (array-ref a i)))
      (set! i (+ i 1)))
    acc))

(define (horner-ok) : bool
  (let
    [a : (Array f64 8) (make-array f64 8)]
    [i : i64 0]
    (while (< i 8)
      (set! (array-ref a i) (cast (- i 3) : f64))
      (set! i (+ i 1)))
    (= (horner (slice-view a 0 8) 2.0) -262.0)))

(define (main) : i64
  (cond [(not (same64)) 1] [(not (same32)) 2] [(not (horner-ok)) 3] [else 42]))