;; Calls with more arguments than a parameter bit set names, used before the
;; arena ends.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (sum
  [a0 : i64]
  [a1 : i64]
  [a2 : i64]
  [a3 : i64]
  [a4 : i64]
  [a5 : i64]
  [a6 : i64]
  [a7 : i64]
  [a8 : i64]
  [a9 : i64]
  [a10 : i64]
  [a11 : i64]
  [a12 : i64]
  [a13 : i64]
  [a14 : i64]
  [a15 : i64]
  [a16 : i64]
  [a17 : i64]
  [a18 : i64]
  [a19 : i64]
  [a20 : i64]
  [a21 : i64]
  [a22 : i64]
  [a23 : i64]
  [a24 : i64]
  [a25 : i64]
  [a26 : i64]
  [a27 : i64]
  [a28 : i64]
  [a29 : i64]
  [a30 : i64]
  [a31 : i64]
  [a32 : i64]
  [a33 : i64]
  [a34 : i64]
  [a35 : i64]
  [a36 : i64]
  [a37 : i64]
  [a38 : i64]
  [a39 : i64]
  [a40 : i64]
  [a41 : i64]
  [a42 : i64]
  [a43 : i64]
  [a44 : i64]
  [a45 : i64]
  [a46 : i64]
  [a47 : i64]
  [a48 : i64]
  [a49 : i64]
  [a50 : i64]
  [a51 : i64]
  [a52 : i64]
  [a53 : i64]
  [a54 : i64]
  [a55 : i64]
  [a56 : i64]
  [a57 : i64]
  [a58 : i64]
  [a59 : i64]
  [a60 : i64]
  [a61 : i64]
  [a62 : i64]
  [a63 : i64]
  [a64 : i64]
  [a65 : i64]
  [a66 : i64]
  [a67 : i64]
  [a68 : i64]
  [a69 : i64]
  [m : (& HS)]) : i64
  (+ a0 a69 m.n (string.string-length (string.copy (& m.s)))))

(define (steal
  [a0 : i64]
  [a1 : i64]
  [a2 : i64]
  [a3 : i64]
  [a4 : i64]
  [a5 : i64]
  [a6 : i64]
  [a7 : i64]
  [a8 : i64]
  [a9 : i64]
  [a10 : i64]
  [a11 : i64]
  [a12 : i64]
  [a13 : i64]
  [a14 : i64]
  [a15 : i64]
  [a16 : i64]
  [a17 : i64]
  [a18 : i64]
  [a19 : i64]
  [a20 : i64]
  [a21 : i64]
  [a22 : i64]
  [a23 : i64]
  [a24 : i64]
  [a25 : i64]
  [a26 : i64]
  [a27 : i64]
  [a28 : i64]
  [a29 : i64]
  [a30 : i64]
  [a31 : i64]
  [a32 : i64]
  [a33 : i64]
  [a34 : i64]
  [a35 : i64]
  [a36 : i64]
  [a37 : i64]
  [a38 : i64]
  [a39 : i64]
  [a40 : i64]
  [a41 : i64]
  [a42 : i64]
  [a43 : i64]
  [a44 : i64]
  [a45 : i64]
  [a46 : i64]
  [a47 : i64]
  [a48 : i64]
  [a49 : i64]
  [a50 : i64]
  [a51 : i64]
  [a52 : i64]
  [a53 : i64]
  [a54 : i64]
  [a55 : i64]
  [a56 : i64]
  [a57 : i64]
  [a58 : i64]
  [a59 : i64]
  [a60 : i64]
  [a61 : i64]
  [a62 : i64]
  [a63 : i64]
  [a64 : i64]
  [a65 : i64]
  [a66 : i64]
  [a67 : i64]
  [a68 : i64]
  [a69 : i64]
  [m : (&mut HS)]) : String
  (replace! m.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [r
      (sum
        0
        1
        2
        3
        4
        5
        6
        7
        8
        9
        10
        11
        12
        13
        14
        15
        16
        17
        18
        19
        20
        21
        22
        23
        24
        25
        26
        27
        28
        29
        30
        31
        32
        33
        34
        35
        36
        37
        38
        39
        40
        41
        42
        43
        44
        45
        46
        47
        48
        49
        50
        51
        52
        53
        54
        55
        56
        57
        58
        59
        60
        61
        62
        63
        64
        65
        66
        67
        68
        69
        (& h))]
    [t
      (in-arena
        o
        (steal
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
          (&mut h)))]
    [k (string.string-length (string.append t "x"))]
    (arena.destroy-safe! o)
    (- (+ r k) 37)))