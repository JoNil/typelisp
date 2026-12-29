;; Two >64-deep inferred global chains starting from an explicit borrow and an
;; auto-borrow: unwinding a depth-64 defer through retry-lookup fallbacks must
;; not latch pending failure into later declarations or callers.
(defenum MyEither
  (MyLeft i64)
  (MyRight i64))

(define (read-fn [f : (& (-> i64 i64))]) : i64
  ((deref f) 0))

(define g0
  (lambda ([x : i64])
    (let
      [r (& g1)]
      ((deref r) x))))
(define g1
  (lambda ([x : i64])
    (g2 (+ x 1))))
(define g2
  (lambda ([x : i64])
    (g3 (+ x 1))))
(define g3
  (lambda ([x : i64])
    (g4 (+ x 1))))
(define g4
  (lambda ([x : i64])
    (g5 (+ x 1))))
(define g5
  (lambda ([x : i64])
    (g6 (+ x 1))))
(define g6
  (lambda ([x : i64])
    (g7 (+ x 1))))
(define g7
  (lambda ([x : i64])
    (g8 (+ x 1))))
(define g8
  (lambda ([x : i64])
    (g9 (+ x 1))))
(define g9
  (lambda ([x : i64])
    (g10 (+ x 1))))
(define g10
  (lambda ([x : i64])
    (g11 (+ x 1))))
(define g11
  (lambda ([x : i64])
    (g12 (+ x 1))))
(define g12
  (lambda ([x : i64])
    (g13 (+ x 1))))
(define g13
  (lambda ([x : i64])
    (g14 (+ x 1))))
(define g14
  (lambda ([x : i64])
    (g15 (+ x 1))))
(define g15
  (lambda ([x : i64])
    (g16 (+ x 1))))
(define g16
  (lambda ([x : i64])
    (g17 (+ x 1))))
(define g17
  (lambda ([x : i64])
    (g18 (+ x 1))))
(define g18
  (lambda ([x : i64])
    (g19 (+ x 1))))
(define g19
  (lambda ([x : i64])
    (g20 (+ x 1))))
(define g20
  (lambda ([x : i64])
    (g21 (+ x 1))))
(define g21
  (lambda ([x : i64])
    (g22 (+ x 1))))
(define g22
  (lambda ([x : i64])
    (g23 (+ x 1))))
(define g23
  (lambda ([x : i64])
    (g24 (+ x 1))))
(define g24
  (lambda ([x : i64])
    (g25 (+ x 1))))
(define g25
  (lambda ([x : i64])
    (g26 (+ x 1))))
(define g26
  (lambda ([x : i64])
    (g27 (+ x 1))))
(define g27
  (lambda ([x : i64])
    (g28 (+ x 1))))
(define g28
  (lambda ([x : i64])
    (g29 (+ x 1))))
(define g29
  (lambda ([x : i64])
    (g30 (+ x 1))))
(define g30
  (lambda ([x : i64])
    (g31 (+ x 1))))
(define g31
  (lambda ([x : i64])
    (g32 (+ x 1))))
(define g32
  (lambda ([x : i64])
    (g33 (+ x 1))))
(define g33
  (lambda ([x : i64])
    (g34 (+ x 1))))
(define g34
  (lambda ([x : i64])
    (g35 (+ x 1))))
(define g35
  (lambda ([x : i64])
    (g36 (+ x 1))))
(define g36
  (lambda ([x : i64])
    (g37 (+ x 1))))
(define g37
  (lambda ([x : i64])
    (g38 (+ x 1))))
(define g38
  (lambda ([x : i64])
    (g39 (+ x 1))))
(define g39
  (lambda ([x : i64])
    (g40 (+ x 1))))
(define g40
  (lambda ([x : i64])
    (g41 (+ x 1))))
(define g41
  (lambda ([x : i64])
    (g42 (+ x 1))))
(define g42
  (lambda ([x : i64])
    (g43 (+ x 1))))
(define g43
  (lambda ([x : i64])
    (g44 (+ x 1))))
(define g44
  (lambda ([x : i64])
    (g45 (+ x 1))))
(define g45
  (lambda ([x : i64])
    (g46 (+ x 1))))
(define g46
  (lambda ([x : i64])
    (g47 (+ x 1))))
(define g47
  (lambda ([x : i64])
    (g48 (+ x 1))))
(define g48
  (lambda ([x : i64])
    (g49 (+ x 1))))
(define g49
  (lambda ([x : i64])
    (g50 (+ x 1))))
(define g50
  (lambda ([x : i64])
    (g51 (+ x 1))))
(define g51
  (lambda ([x : i64])
    (g52 (+ x 1))))
(define g52
  (lambda ([x : i64])
    (g53 (+ x 1))))
(define g53
  (lambda ([x : i64])
    (g54 (+ x 1))))
(define g54
  (lambda ([x : i64])
    (g55 (+ x 1))))
(define g55
  (lambda ([x : i64])
    (g56 (+ x 1))))
(define g56
  (lambda ([x : i64])
    (g57 (+ x 1))))
(define g57
  (lambda ([x : i64])
    (g58 (+ x 1))))
(define g58
  (lambda ([x : i64])
    (g59 (+ x 1))))
(define g59
  (lambda ([x : i64])
    (g60 (+ x 1))))
(define g60
  (lambda ([x : i64])
    (g61 (+ x 1))))
(define g61
  (lambda ([x : i64])
    (g62 (+ x 1))))
(define g62
  (lambda ([x : i64])
    (g63 (+ x 1))))
(define g63
  (lambda ([x : i64])
    (g64 (+ x 1))))
(define g64
  (lambda ([x : i64])
    (g65 (+ x 1))))
(define g65
  (lambda ([x : i64])
    x))
(define a0
  (lambda ([x : i64])
    (+ (read-fn a1) x)))
(define a1
  (lambda ([x : i64])
    (a2 (+ x 1))))
(define a2
  (lambda ([x : i64])
    (a3 (+ x 1))))
(define a3
  (lambda ([x : i64])
    (a4 (+ x 1))))
(define a4
  (lambda ([x : i64])
    (a5 (+ x 1))))
(define a5
  (lambda ([x : i64])
    (a6 (+ x 1))))
(define a6
  (lambda ([x : i64])
    (a7 (+ x 1))))
(define a7
  (lambda ([x : i64])
    (a8 (+ x 1))))
(define a8
  (lambda ([x : i64])
    (a9 (+ x 1))))
(define a9
  (lambda ([x : i64])
    (a10 (+ x 1))))
(define a10
  (lambda ([x : i64])
    (a11 (+ x 1))))
(define a11
  (lambda ([x : i64])
    (a12 (+ x 1))))
(define a12
  (lambda ([x : i64])
    (a13 (+ x 1))))
(define a13
  (lambda ([x : i64])
    (a14 (+ x 1))))
(define a14
  (lambda ([x : i64])
    (a15 (+ x 1))))
(define a15
  (lambda ([x : i64])
    (a16 (+ x 1))))
(define a16
  (lambda ([x : i64])
    (a17 (+ x 1))))
(define a17
  (lambda ([x : i64])
    (a18 (+ x 1))))
(define a18
  (lambda ([x : i64])
    (a19 (+ x 1))))
(define a19
  (lambda ([x : i64])
    (a20 (+ x 1))))
(define a20
  (lambda ([x : i64])
    (a21 (+ x 1))))
(define a21
  (lambda ([x : i64])
    (a22 (+ x 1))))
(define a22
  (lambda ([x : i64])
    (a23 (+ x 1))))
(define a23
  (lambda ([x : i64])
    (a24 (+ x 1))))
(define a24
  (lambda ([x : i64])
    (a25 (+ x 1))))
(define a25
  (lambda ([x : i64])
    (a26 (+ x 1))))
(define a26
  (lambda ([x : i64])
    (a27 (+ x 1))))
(define a27
  (lambda ([x : i64])
    (a28 (+ x 1))))
(define a28
  (lambda ([x : i64])
    (a29 (+ x 1))))
(define a29
  (lambda ([x : i64])
    (a30 (+ x 1))))
(define a30
  (lambda ([x : i64])
    (a31 (+ x 1))))
(define a31
  (lambda ([x : i64])
    (a32 (+ x 1))))
(define a32
  (lambda ([x : i64])
    (a33 (+ x 1))))
(define a33
  (lambda ([x : i64])
    (a34 (+ x 1))))
(define a34
  (lambda ([x : i64])
    (a35 (+ x 1))))
(define a35
  (lambda ([x : i64])
    (a36 (+ x 1))))
(define a36
  (lambda ([x : i64])
    (a37 (+ x 1))))
(define a37
  (lambda ([x : i64])
    (a38 (+ x 1))))
(define a38
  (lambda ([x : i64])
    (a39 (+ x 1))))
(define a39
  (lambda ([x : i64])
    (a40 (+ x 1))))
(define a40
  (lambda ([x : i64])
    (a41 (+ x 1))))
(define a41
  (lambda ([x : i64])
    (a42 (+ x 1))))
(define a42
  (lambda ([x : i64])
    (a43 (+ x 1))))
(define a43
  (lambda ([x : i64])
    (a44 (+ x 1))))
(define a44
  (lambda ([x : i64])
    (a45 (+ x 1))))
(define a45
  (lambda ([x : i64])
    (a46 (+ x 1))))
(define a46
  (lambda ([x : i64])
    (a47 (+ x 1))))
(define a47
  (lambda ([x : i64])
    (a48 (+ x 1))))
(define a48
  (lambda ([x : i64])
    (a49 (+ x 1))))
(define a49
  (lambda ([x : i64])
    (a50 (+ x 1))))
(define a50
  (lambda ([x : i64])
    (a51 (+ x 1))))
(define a51
  (lambda ([x : i64])
    (a52 (+ x 1))))
(define a52
  (lambda ([x : i64])
    (a53 (+ x 1))))
(define a53
  (lambda ([x : i64])
    (a54 (+ x 1))))
(define a54
  (lambda ([x : i64])
    (a55 (+ x 1))))
(define a55
  (lambda ([x : i64])
    (a56 (+ x 1))))
(define a56
  (lambda ([x : i64])
    (a57 (+ x 1))))
(define a57
  (lambda ([x : i64])
    (a58 (+ x 1))))
(define a58
  (lambda ([x : i64])
    (a59 (+ x 1))))
(define a59
  (lambda ([x : i64])
    (a60 (+ x 1))))
(define a60
  (lambda ([x : i64])
    (a61 (+ x 1))))
(define a61
  (lambda ([x : i64])
    (a62 (+ x 1))))
(define a62
  (lambda ([x : i64])
    (a63 (+ x 1))))
(define a63
  (lambda ([x : i64])
    (a64 (+ x 1))))
(define a64
  (lambda ([x : i64])
    (a65 (+ x 1))))
(define a65
  (lambda ([x : i64])
    x))