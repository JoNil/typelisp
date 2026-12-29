;; A cycle deeper than the 64-step trampoline bound still rejects cleanly.
(define (read-fn [f : (& (-> i64 i64))]) : i64
  ((deref f) 0))

(define c0
  (lambda ([x : i64])
    (+ (read-fn c1) x)))
(define c1
  (lambda ([x : i64])
    (c2 (+ x 1))))
(define c2
  (lambda ([x : i64])
    (c3 (+ x 1))))
(define c3
  (lambda ([x : i64])
    (c4 (+ x 1))))
(define c4
  (lambda ([x : i64])
    (c5 (+ x 1))))
(define c5
  (lambda ([x : i64])
    (c6 (+ x 1))))
(define c6
  (lambda ([x : i64])
    (c7 (+ x 1))))
(define c7
  (lambda ([x : i64])
    (c8 (+ x 1))))
(define c8
  (lambda ([x : i64])
    (c9 (+ x 1))))
(define c9
  (lambda ([x : i64])
    (c10 (+ x 1))))
(define c10
  (lambda ([x : i64])
    (c11 (+ x 1))))
(define c11
  (lambda ([x : i64])
    (c12 (+ x 1))))
(define c12
  (lambda ([x : i64])
    (c13 (+ x 1))))
(define c13
  (lambda ([x : i64])
    (c14 (+ x 1))))
(define c14
  (lambda ([x : i64])
    (c15 (+ x 1))))
(define c15
  (lambda ([x : i64])
    (c16 (+ x 1))))
(define c16
  (lambda ([x : i64])
    (c17 (+ x 1))))
(define c17
  (lambda ([x : i64])
    (c18 (+ x 1))))
(define c18
  (lambda ([x : i64])
    (c19 (+ x 1))))
(define c19
  (lambda ([x : i64])
    (c20 (+ x 1))))
(define c20
  (lambda ([x : i64])
    (c21 (+ x 1))))
(define c21
  (lambda ([x : i64])
    (c22 (+ x 1))))
(define c22
  (lambda ([x : i64])
    (c23 (+ x 1))))
(define c23
  (lambda ([x : i64])
    (c24 (+ x 1))))
(define c24
  (lambda ([x : i64])
    (c25 (+ x 1))))
(define c25
  (lambda ([x : i64])
    (c26 (+ x 1))))
(define c26
  (lambda ([x : i64])
    (c27 (+ x 1))))
(define c27
  (lambda ([x : i64])
    (c28 (+ x 1))))
(define c28
  (lambda ([x : i64])
    (c29 (+ x 1))))
(define c29
  (lambda ([x : i64])
    (c30 (+ x 1))))
(define c30
  (lambda ([x : i64])
    (c31 (+ x 1))))
(define c31
  (lambda ([x : i64])
    (c32 (+ x 1))))
(define c32
  (lambda ([x : i64])
    (c33 (+ x 1))))
(define c33
  (lambda ([x : i64])
    (c34 (+ x 1))))
(define c34
  (lambda ([x : i64])
    (c35 (+ x 1))))
(define c35
  (lambda ([x : i64])
    (c36 (+ x 1))))
(define c36
  (lambda ([x : i64])
    (c37 (+ x 1))))
(define c37
  (lambda ([x : i64])
    (c38 (+ x 1))))
(define c38
  (lambda ([x : i64])
    (c39 (+ x 1))))
(define c39
  (lambda ([x : i64])
    (c40 (+ x 1))))
(define c40
  (lambda ([x : i64])
    (c41 (+ x 1))))
(define c41
  (lambda ([x : i64])
    (c42 (+ x 1))))
(define c42
  (lambda ([x : i64])
    (c43 (+ x 1))))
(define c43
  (lambda ([x : i64])
    (c44 (+ x 1))))
(define c44
  (lambda ([x : i64])
    (c45 (+ x 1))))
(define c45
  (lambda ([x : i64])
    (c46 (+ x 1))))
(define c46
  (lambda ([x : i64])
    (c47 (+ x 1))))
(define c47
  (lambda ([x : i64])
    (c48 (+ x 1))))
(define c48
  (lambda ([x : i64])
    (c49 (+ x 1))))
(define c49
  (lambda ([x : i64])
    (c50 (+ x 1))))
(define c50
  (lambda ([x : i64])
    (c51 (+ x 1))))
(define c51
  (lambda ([x : i64])
    (c52 (+ x 1))))
(define c52
  (lambda ([x : i64])
    (c53 (+ x 1))))
(define c53
  (lambda ([x : i64])
    (c54 (+ x 1))))
(define c54
  (lambda ([x : i64])
    (c55 (+ x 1))))
(define c55
  (lambda ([x : i64])
    (c56 (+ x 1))))
(define c56
  (lambda ([x : i64])
    (c57 (+ x 1))))
(define c57
  (lambda ([x : i64])
    (c58 (+ x 1))))
(define c58
  (lambda ([x : i64])
    (c59 (+ x 1))))
(define c59
  (lambda ([x : i64])
    (c60 (+ x 1))))
(define c60
  (lambda ([x : i64])
    (c61 (+ x 1))))
(define c61
  (lambda ([x : i64])
    (c62 (+ x 1))))
(define c62
  (lambda ([x : i64])
    (c63 (+ x 1))))
(define c63
  (lambda ([x : i64])
    (c64 (+ x 1))))
(define c64
  (lambda ([x : i64])
    (c65 (+ x 1))))
(define c65
  (lambda ([x : i64])
    (c0 (+ x 1))))

(define (main) : i64
  (c0 0))