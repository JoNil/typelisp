;; Regression test for #13022 and its sibling deref-only bit-shift sites:
;; a 64-parameter function with a deref-only ref parameter at index 0 (so
;; opt-direct-call-add-deref-only! analyzes it) and tracked deref-only
;; string/ref arguments passed at indices >= 60 (exercising opt-deref-step
;; and opt-fwd-call-ro-hits at --opt-level 2).
(import stdlib.string)

(defstruct Pair
  (a i64)
  (b i64))

(define (read-wide
  [s0 : (& str)]
  [x1 : i64]
  [x2 : i64]
  [x3 : i64]
  [x4 : i64]
  [x5 : i64]
  [x6 : i64]
  [x7 : i64]
  [x8 : i64]
  [x9 : i64]
  [x10 : i64]
  [x11 : i64]
  [x12 : i64]
  [x13 : i64]
  [x14 : i64]
  [x15 : i64]
  [x16 : i64]
  [x17 : i64]
  [x18 : i64]
  [x19 : i64]
  [x20 : i64]
  [x21 : i64]
  [x22 : i64]
  [x23 : i64]
  [x24 : i64]
  [x25 : i64]
  [x26 : i64]
  [x27 : i64]
  [x28 : i64]
  [x29 : i64]
  [x30 : i64]
  [x31 : i64]
  [x32 : i64]
  [x33 : i64]
  [x34 : i64]
  [x35 : i64]
  [x36 : i64]
  [x37 : i64]
  [x38 : i64]
  [x39 : i64]
  [x40 : i64]
  [x41 : i64]
  [x42 : i64]
  [x43 : i64]
  [x44 : i64]
  [x45 : i64]
  [x46 : i64]
  [x47 : i64]
  [x48 : i64]
  [x49 : i64]
  [x50 : i64]
  [x51 : i64]
  [x52 : i64]
  [x53 : i64]
  [x54 : i64]
  [x55 : i64]
  [x56 : i64]
  [x57 : i64]
  [x58 : i64]
  [x59 : i64]
  [s : (& str)]
  [p : (& Pair)]
  [x62 : i64]
  [t : String]) : i64
  (let
    [acc : i64
      (+
        (string.string-length s0)
        x1
        x15
        x16
        x31
        x59
        x62
        (string.string-length s)
        (string.string-length t)
        p.a
        p.b)]
    (if (< x1 0)
      (+
        acc
        (read-wide
          s0
          (- x1 1)
          x2
          x3
          x4
          x5
          x6
          x7
          x8
          x9
          x10
          x11
          x12
          x13
          x14
          x15
          x16
          x17
          x18
          x19
          x20
          x21
          x22
          x23
          x24
          x25
          x26
          x27
          x28
          x29
          x30
          x31
          x32
          x33
          x34
          x35
          x36
          x37
          x38
          x39
          x40
          x41
          x42
          x43
          x44
          x45
          x46
          x47
          x48
          x49
          x50
          x51
          x52
          x53
          x54
          x55
          x56
          x57
          x58
          x59
          s
          p
          x62
          t))
      acc)))

(define (pass-wide [s : (& str)] [p : (& Pair)] [t : String]) : i64
  (read-wide
    "a"
    1
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    2
    3
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    4
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    0
    5
    s
    p
    6
    t))

(define (main) : i64
  (let
    [s (string.append "ab" "cd")]
    [t (string.append "ef" "gh")]
    [p (Pair 10 7)]
    [r1 : i64 (pass-wide (& s) (& p) (string.copy t))]
    [r2 : i64
      (read-wide
        "a"
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        (& s)
        (& p)
        1
        (string.copy t))]
    ;; r1 = 1 + 1+2+3+4+5+6 + 4+4 + 10+7 = 47
    ;; r2 = 1 + 1 + 4+4 + 10+7 = 27
    ;; s len = 4, t len = 4, p.a = 10 -> 47 + 27 + 4 + 4 + 10 = 92
    (+ r1 r2 (string.string-length s) (string.string-length t) p.a)))