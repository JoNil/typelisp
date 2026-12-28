;; More values are alive than there are registers, so most have a slot of the
;; frame. No program text takes an address: only the register allocator decides
;; which of them share bytes. The weights are all different, so two values that
;; change places are seen as well.
(define (mix [a : i64] [b : i64]) : i64
  (if (> b 1000000)
    (mix a (- b 1000000))
    (+ (* a 3) b)))

(define (mixf [a : f64] [n : i64]) : f64
  (if (> n 1000000)
    (mixf a (- n 1000000))
    (+ a (cast n : f64))))

(define (two [x : i64] [n : i64]) : (Array i64 2)
  (if (> n 1000000)
    (two x (- n 1000000))
    (array x (+ x n))))

;; Every value lives across all later calls.
(define (across-calls [s : i64]) : i64
  (let
    [v0 : i64 (mix (+ s 0) 0)]
    [v1 : i64 (mix (+ s 1) 7)]
    [v2 : i64 (mix (+ s 2) 14)]
    [v3 : i64 (mix (+ s 3) 21)]
    [v4 : i64 (mix (+ s 4) 28)]
    [v5 : i64 (mix (+ s 5) 35)]
    [v6 : i64 (mix (+ s 6) 42)]
    [v7 : i64 (mix (+ s 7) 49)]
    [v8 : i64 (mix (+ s 8) 56)]
    [v9 : i64 (mix (+ s 9) 63)]
    [v10 : i64 (mix (+ s 10) 70)]
    [v11 : i64 (mix (+ s 11) 77)]
    [v12 : i64 (mix (+ s 12) 84)]
    [v13 : i64 (mix (+ s 13) 91)]
    [v14 : i64 (mix (+ s 14) 98)]
    [v15 : i64 (mix (+ s 15) 105)]
    [v16 : i64 (mix (+ s 16) 112)]
    [v17 : i64 (mix (+ s 17) 119)]
    [v18 : i64 (mix (+ s 18) 126)]
    [v19 : i64 (mix (+ s 19) 133)]
    [v20 : i64 (mix (+ s 20) 140)]
    [v21 : i64 (mix (+ s 21) 147)]
    [f0 : f64 (mixf (cast (+ s 0) : f64) 0)]
    [f1 : f64 (mixf (cast (+ s 1) : f64) 1)]
    [f2 : f64 (mixf (cast (+ s 2) : f64) 2)]
    [f3 : f64 (mixf (cast (+ s 3) : f64) 3)]
    [f4 : f64 (mixf (cast (+ s 4) : f64) 4)]
    [f5 : f64 (mixf (cast (+ s 5) : f64) 5)]
    (+
      (* v0 3)
      (+
        (* v1 4)
        (+
          (* v2 7)
          (+
            (* v3 12)
            (+
              (* v4 19)
              (+
                (* v5 28)
                (+
                  (* v6 39)
                  (+
                    (* v7 52)
                    (+
                      (* v8 67)
                      (+
                        (* v9 84)
                        (+
                          (* v10 103)
                          (+
                            (* v11 124)
                            (+
                              (* v12 147)
                              (+
                                (* v13 172)
                                (+
                                  (* v14 199)
                                  (+
                                    (* v15 228)
                                    (+
                                      (* v16 259)
                                      (+
                                        (* v17 292)
                                        (+
                                          (* v18 327)
                                          (+
                                            (* v19 364)
                                            (+
                                              (* v20 403)
                                              (+
                                                (* v21 444)
                                                (+
                                                  (* (cast f0 : i64) 1000)
                                                  (+
                                                    (* (cast f1 : i64) 1001)
                                                    (+
                                                      (* (cast f2 : i64) 1002)
                                                      (+
                                                        (* (cast f3 : i64) 1003)
                                                        (+
                                                          (*
                                                            (cast f4 : i64)
                                                            1004)
                                                          (*
                                                            (cast f5 : i64)
                                                            1005))))))))))))))))))))))))))))))

;; The values move one place on every trip: a ring of copies between slots.
(define (round-loop [s : i64] [n : i64]) : i64
  (let
    [v0 : i64 (+ s 0)]
    [v1 : i64 (+ s 1)]
    [v2 : i64 (+ s 4)]
    [v3 : i64 (+ s 9)]
    [v4 : i64 (+ s 16)]
    [v5 : i64 (+ s 25)]
    [v6 : i64 (+ s 36)]
    [v7 : i64 (+ s 49)]
    [v8 : i64 (+ s 64)]
    [v9 : i64 (+ s 81)]
    [v10 : i64 (+ s 100)]
    [v11 : i64 (+ s 121)]
    [v12 : i64 (+ s 144)]
    [v13 : i64 (+ s 169)]
    [v14 : i64 (+ s 196)]
    [v15 : i64 (+ s 225)]
    [v16 : i64 (+ s 256)]
    [v17 : i64 (+ s 289)]
    [v18 : i64 (+ s 324)]
    [v19 : i64 (+ s 361)]
    [i : i64 0]
    (while (< i n)
      (let
        [t : i64 (mix v0 i)]
        (set! v0 v1)
        (set! v1 v2)
        (set! v2 v3)
        (set! v3 v4)
        (set! v4 v5)
        (set! v5 v6)
        (set! v6 v7)
        (set! v7 v8)
        (set! v8 v9)
        (set! v9 v10)
        (set! v10 v11)
        (set! v11 v12)
        (set! v12 v13)
        (set! v13 v14)
        (set! v14 v15)
        (set! v15 v16)
        (set! v16 v17)
        (set! v17 v18)
        (set! v18 v19)
        (set! v19 t))
      (+= i 1))
    (+
      (* v0 3)
      (+
        (* v1 4)
        (+
          (* v2 7)
          (+
            (* v3 12)
            (+
              (* v4 19)
              (+
                (* v5 28)
                (+
                  (* v6 39)
                  (+
                    (* v7 52)
                    (+
                      (* v8 67)
                      (+
                        (* v9 84)
                        (+
                          (* v10 103)
                          (+
                            (* v11 124)
                            (+
                              (* v12 147)
                              (+
                                (* v13 172)
                                (+
                                  (* v14 199)
                                  (+
                                    (* v15 228)
                                    (+
                                      (* v16 259)
                                      (+
                                        (* v17 292)
                                        (+ (* v18 327) (* v19 364))))))))))))))))))))))

;; Both arms need slots of their own while the values from before stay alive.
(define (over-branch [s : i64]) : i64
  (let
    [v0 : i64 (mix s 0)]
    [v1 : i64 (mix s 1)]
    [v2 : i64 (mix s 2)]
    [v3 : i64 (mix s 3)]
    [v4 : i64 (mix s 4)]
    [v5 : i64 (mix s 5)]
    [v6 : i64 (mix s 6)]
    [v7 : i64 (mix s 7)]
    [v8 : i64 (mix s 8)]
    [v9 : i64 (mix s 9)]
    [v10 : i64 (mix s 10)]
    [v11 : i64 (mix s 11)]
    [v12 : i64 (mix s 12)]
    [v13 : i64 (mix s 13)]
    [v14 : i64 (mix s 14)]
    [v15 : i64 (mix s 15)]
    [r : i64 0]
    (if (= (bit-and s 1) 0)
      (let
        [a0 : i64 (mix v0 1)]
        [a1 : i64 (mix v1 2)]
        [a2 : i64 (mix v2 3)]
        [a3 : i64 (mix v3 4)]
        [a4 : i64 (mix v4 5)]
        [a5 : i64 (mix v5 6)]
        [a6 : i64 (mix v6 7)]
        [a7 : i64 (mix v7 8)]
        [a8 : i64 (mix v8 9)]
        [a9 : i64 (mix v9 10)]
        [a10 : i64 (mix v10 11)]
        [a11 : i64 (mix v11 12)]
        [a12 : i64 (mix v12 13)]
        [a13 : i64 (mix v13 14)]
        [a14 : i64 (mix v14 15)]
        [a15 : i64 (mix v15 16)]
        (set!
          r
          (+
            (* a0 3)
            (+
              (* a1 4)
              (+
                (* a2 7)
                (+
                  (* a3 12)
                  (+
                    (* a4 19)
                    (+
                      (* a5 28)
                      (+
                        (* a6 39)
                        (+
                          (* a7 52)
                          (+
                            (* a8 67)
                            (+
                              (* a9 84)
                              (+
                                (* a10 103)
                                (+
                                  (* a11 124)
                                  (+
                                    (* a12 147)
                                    (+ (* a13 172) (+ (* a14 199) (* a15 228))))))))))))))))))
      (let
        [c0 : i64 (mix v15 2)]
        [c1 : i64 (mix v14 3)]
        [c2 : i64 (mix v13 4)]
        [c3 : i64 (mix v12 5)]
        [c4 : i64 (mix v11 6)]
        [c5 : i64 (mix v10 7)]
        [c6 : i64 (mix v9 8)]
        [c7 : i64 (mix v8 9)]
        [c8 : i64 (mix v7 10)]
        [c9 : i64 (mix v6 11)]
        [c10 : i64 (mix v5 12)]
        [c11 : i64 (mix v4 13)]
        [c12 : i64 (mix v3 14)]
        [c13 : i64 (mix v2 15)]
        [c14 : i64 (mix v1 16)]
        [c15 : i64 (mix v0 17)]
        (set!
          r
          (+
            (* c0 3)
            (+
              (* c1 4)
              (+
                (* c2 7)
                (+
                  (* c3 12)
                  (+
                    (* c4 19)
                    (+
                      (* c5 28)
                      (+
                        (* c6 39)
                        (+
                          (* c7 52)
                          (+
                            (* c8 67)
                            (+
                              (* c9 84)
                              (+
                                (* c10 103)
                                (+
                                  (* c11 124)
                                  (+
                                    (* c12 147)
                                    (+ (* c13 172) (+ (* c14 199) (* c15 228)))))))))))))))))))
    (+
      r
      (+
        (* v0 4)
        (+
          (* v1 5)
          (+
            (* v2 8)
            (+
              (* v3 13)
              (+
                (* v4 20)
                (+
                  (* v5 29)
                  (+
                    (* v6 40)
                    (+
                      (* v7 53)
                      (+
                        (* v8 68)
                        (+
                          (* v9 85)
                          (+
                            (* v10 104)
                            (+
                              (* v11 125)
                              (+
                                (* v12 148)
                                (+ (* v13 173) (+ (* v14 200) (* v15 229)))))))))))))))))))

;; Results of two words, held by value across calls beside single words.
(define (groups [s : i64]) : i64
  (let
    [p0 : (Array i64 2) (two (+ s 0) 1)]
    [v0 : i64 (mix s 0)]
    [p1 : (Array i64 2) (two (+ s 10) 2)]
    [v1 : i64 (mix s 1)]
    [p2 : (Array i64 2) (two (+ s 20) 3)]
    [v2 : i64 (mix s 2)]
    [p3 : (Array i64 2) (two (+ s 30) 4)]
    [v3 : i64 (mix s 3)]
    [p4 : (Array i64 2) (two (+ s 40) 5)]
    [v4 : i64 (mix s 4)]
    [p5 : (Array i64 2) (two (+ s 50) 6)]
    [v5 : i64 (mix s 5)]
    [p6 : (Array i64 2) (two (+ s 60) 7)]
    [v6 : i64 (mix s 6)]
    [p7 : (Array i64 2) (two (+ s 70) 8)]
    [v7 : i64 (mix s 7)]
    (+
      (+ (* (array-ref p0 0) 3) (* (array-ref p0 1) 4))
      (+
        (+ (* (array-ref p1 0) 4) (* (array-ref p1 1) 5))
        (+
          (+ (* (array-ref p2 0) 7) (* (array-ref p2 1) 8))
          (+
            (+ (* (array-ref p3 0) 12) (* (array-ref p3 1) 13))
            (+
              (+ (* (array-ref p4 0) 19) (* (array-ref p4 1) 20))
              (+
                (+ (* (array-ref p5 0) 28) (* (array-ref p5 1) 29))
                (+
                  (+ (* (array-ref p6 0) 39) (* (array-ref p6 1) 40))
                  (+
                    (+ (* (array-ref p7 0) 52) (* (array-ref p7 1) 53))
                    (+
                      (* v0 5)
                      (+
                        (* v1 6)
                        (+
                          (* v2 9)
                          (+
                            (* v3 14)
                            (+ (* v4 21) (+ (* v5 30) (+ (* v6 41) (* v7 54))))))))))))))))))

(define (main) : i64
  (unless (= (across-calls 5) 651380) (return 1))
  (unless (= (round-loop 9 47) 3286531) (return 2))
  (unless (= (over-branch 4) 137224) (return 3))
  (unless (= (over-branch 7) 154424) (return 4))
  (unless (= (groups 13) 31020) (return 5))
  42)