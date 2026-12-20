;; Deterministic optimization and regalloc growth shapes (zero MIR fallbacks
;; allowed at -O2 on Linux ELF64 and Windows COFF64):
;; 1. >=1000 checked array accesses (macro-expanded bounds-checked reads)
;; 2. Wide live-value pressure across calls (16 live i64 values across calls)
;; 3. 64-arm switch + branch diamond
;; 4. Deep recursive and multi-stage call chain
;; 5. Long arithmetic / CSE DAG chain
;; CLI: `run` prints deterministic checksum and exits 0.
(import stdlib.comptime)
(import stdlib.io)
(import stdlib.string)

(define (mix64 [h : i64] [v : i64]) : i64
  (let
    [x : i64 (bit-xor h (+ v 2654435761))]
    [y : i64 (bit-xor x (shr x 17))]
    [z : i64 (* (bit-and y 281474976710655) 1099511628211)]
    (bit-and (bit-xor z (shr z 23)) 4503599627370495)))

;; ---- 1. >=1000 checked array accesses ----
(defmacro (checked-read-batch-256 [arr : Expr] [acc : Expr] [base : Expr]) : Expr
  (let
    [stmts : comptime.ExprList (comptime.expr-list-empty)]
    [i : i64 255]
    (while (>= i 0)
      (let
        [idx : Expr (comptime.expr-int (% i 16))]
        [stmt : Expr
          `(set!
            ,acc
            (bit-and
              (+ (* ,acc 3) (array-ref ,arr (bit-and (+ ,base ,idx) 15)))
              4503599627370495))]
        (set! stmts (comptime.expr-list-cons stmt stmts)))
      (-= i 1))
    `,(comptime.expr-begin-unit stmts)))

(define (growth-checked-reads-a [arr : (& (__tl_dyn-array i64))] [base : i64]) : i64
  (let
    [acc : i64 (+ base 11)]
    (checked-read-batch-256 (deref arr) acc base)
    acc))

(define (growth-checked-reads-b [arr : (& (__tl_dyn-array i64))] [base : i64]) : i64
  (let
    [acc : i64 (+ base 23)]
    (checked-read-batch-256 (deref arr) acc base)
    acc))

(define (growth-checked-reads-c [arr : (& (__tl_dyn-array i64))] [base : i64]) : i64
  (let
    [acc : i64 (+ base 37)]
    (checked-read-batch-256 (deref arr) acc base)
    acc))

(define (growth-checked-reads-d [arr : (& (__tl_dyn-array i64))] [base : i64]) : i64
  (let
    [acc : i64 (+ base 53)]
    (checked-read-batch-256 (deref arr) acc base)
    acc))

(define (growth-checked-1024 [seed : i64]) : i64
  (let
    [arr : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    [i : i64 0]
    (while (< i 16)
      (set! (array-ref arr i) (+ (* (+ seed i) 19) (* i 7)))
      (+= i 1))
    (let
      [a : i64 (growth-checked-reads-a (& arr) (bit-and seed 15))]
      [b : i64 (growth-checked-reads-b (& arr) (bit-and (+ seed 3) 15))]
      [c : i64 (growth-checked-reads-c (& arr) (bit-and (+ seed 7) 15))]
      [d : i64 (growth-checked-reads-d (& arr) (bit-and (+ seed 11) 15))]
      (mix64 (mix64 a b) (mix64 c d)))))

;; ---- 2. Wide live-value pressure across calls ----
(define (pressure-callee [x : i64] [y : i64] [z : i64]) : i64
  (let
    [acc : i64 (bit-xor (* x 13) (* y 17))]
    [i : i64 0]
    (while (< i 4)
      (set! acc (bit-and (+ (* acc 5) (+ z (* i 29))) 4503599627370495))
      (+= i 1))
    acc))

(define (growth-wide-live-pressure [seed : i64]) : i64
  (let
    [v0 : i64 (+ (* seed 3) 1)]
    [v1 : i64 (+ (* seed 5) 2)]
    [v2 : i64 (+ (* seed 7) 3)]
    [v3 : i64 (+ (* seed 11) 4)]
    [v4 : i64 (+ (* seed 13) 5)]
    [v5 : i64 (+ (* seed 17) 6)]
    [v6 : i64 (+ (* seed 19) 7)]
    [v7 : i64 (+ (* seed 23) 8)]
    [v8 : i64 (+ (* seed 29) 9)]
    [v9 : i64 (+ (* seed 31) 10)]
    [v10 : i64 (+ (* seed 37) 11)]
    [v11 : i64 (+ (* seed 41) 12)]
    [v12 : i64 (+ (* seed 43) 13)]
    [v13 : i64 (+ (* seed 47) 14)]
    [v14 : i64 (+ (* seed 53) 15)]
    [v15 : i64 (+ (* seed 59) 16)]
    [c0 : i64 (pressure-callee v0 v1 v2)]
    [c1 : i64 (pressure-callee (+ v3 c0) v4 v5)]
    [c2 : i64 (pressure-callee (+ v6 c1) v7 v8)]
    [c3 : i64 (pressure-callee (+ v9 c2) v10 v11)]
    [c4 : i64 (pressure-callee (+ v12 c3) v13 v14)]
    [lo : i64
      (+ (+ (+ (+ v0 v1) (+ v2 v3)) (+ (+ v4 v5) (+ v6 v7))) (+ (+ c0 c1) c2))]
    [hi : i64
      (+ (+ (+ (+ v8 v9) (+ v10 v11)) (+ (+ v12 v13) (+ v14 v15))) (+ c3 c4))]
    (mix64 lo hi)))

;; ---- 3. 64-arm switch + branch diamond ----
(define (growth-switch-64 [k : i64] [x : i64]) : i64
  (match (bit-and k 63)
    [0 (+ (* x 3) 1)]
    [1 (+ (* x 5) 2)]
    [2 (+ (* x 7) 3)]
    [3 (+ (* x 11) 4)]
    [4 (+ (* x 13) 5)]
    [5 (+ (* x 17) 6)]
    [6 (+ (* x 19) 7)]
    [7 (+ (* x 23) 8)]
    [8 (bit-xor (* x 3) 109)]
    [9 (bit-xor (* x 5) 211)]
    [10 (bit-xor (* x 7) 313)]
    [11 (bit-xor (* x 11) 419)]
    [12 (bit-xor (* x 13) 521)]
    [13 (bit-xor (* x 17) 631)]
    [14 (bit-xor (* x 19) 733)]
    [15 (bit-xor (* x 23) 839)]
    [16 (- (* x 9) 17)]
    [17 (- (* x 10) 19)]
    [18 (- (* x 12) 23)]
    [19 (- (* x 14) 29)]
    [20 (- (* x 15) 31)]
    [21 (- (* x 18) 37)]
    [22 (- (* x 20) 41)]
    [23 (- (* x 21) 43)]
    [24 (+ (shr x 1) 47)]
    [25 (+ (shr x 2) 53)]
    [26 (+ (shr x 3) 59)]
    [27 (+ (shr x 4) 61)]
    [28 (+ (shr x 5) 67)]
    [29 (+ (shr x 6) 71)]
    [30 (+ (shr x 7) 73)]
    [31 (+ (shr x 8) 79)]
    [32 (+ (bit-and x 255) 83)]
    [33 (+ (bit-and x 511) 89)]
    [34 (+ (bit-and x 1023) 97)]
    [35 (+ (bit-and x 2047) 101)]
    [36 (+ (bit-and x 4095) 103)]
    [37 (+ (bit-and x 8191) 107)]
    [38 (+ (bit-and x 16383) 109)]
    [39 (+ (bit-and x 32767) 113)]
    [40 (+ (* (bit-and x 63) 13) 127)]
    [41 (+ (* (bit-and x 63) 17) 131)]
    [42 (+ (* (bit-and x 63) 19) 137)]
    [43 (+ (* (bit-and x 63) 23) 139)]
    [44 (+ (* (bit-and x 63) 29) 149)]
    [45 (+ (* (bit-and x 63) 31) 151)]
    [46 (+ (* (bit-and x 63) 37) 157)]
    [47 (+ (* (bit-and x 63) 41) 163)]
    [48 (bit-xor (+ x 167) (shr x 3))]
    [49 (bit-xor (+ x 173) (shr x 4))]
    [50 (bit-xor (+ x 179) (shr x 5))]
    [51 (bit-xor (+ x 181) (shr x 6))]
    [52 (bit-xor (+ x 191) (shr x 7))]
    [53 (bit-xor (+ x 193) (shr x 8))]
    [54 (bit-xor (+ x 197) (shr x 9))]
    [55 (bit-xor (+ x 199) (shr x 10))]
    [56 (+ (* x 4) 211)]
    [57 (+ (* x 6) 223)]
    [58 (+ (* x 8) 227)]
    [59 (+ (* x 12) 229)]
    [60 (+ (* x 16) 233)]
    [61 (+ (* x 20) 239)]
    [62 (+ (* x 24) 241)]
    [_ (+ (* x 28) 251)]))

(define (growth-switch-64-diamond [seed : i64]) : i64
  (let
    [acc : i64 seed]
    [i : i64 0]
    (while (< i 64)
      (let
        [sw : i64 (growth-switch-64 (+ i seed) acc)]
        [d0 : i64
          (if (= (bit-and sw 1) 0)
            (+ (* sw 3) i)
            (bit-xor sw (+ i 17)))]
        [d1 : i64
          (if (= (bit-and d0 2) 0)
            (+ d0 (shr sw 2))
            (- d0 (bit-and sw 31)))]
        [d2 : i64
          (if (< d1 0)
            (+ (- 0 d1) 9)
            (+ d1 13))]
        (set! acc (bit-and (+ acc d2) 4503599627370495)))
      (+= i 1))
    acc))

;; ---- 4. Deep recursive and multi-stage call chain ----
(define (growth-chain-08 [x : i64] [y : i64]) : i64
  (let
    [acc : i64 (+ (* x 3) y)]
    [i : i64 0]
    (while (< i 3)
      (set!
        acc
        (bit-and (bit-xor (+ acc (* i 11)) (shr acc 2)) 4503599627370495))
      (+= i 1))
    acc))

(define (growth-chain-07 [x : i64] [y : i64]) : i64
  (+ (growth-chain-08 (+ x 7) (bit-xor y 3)) (bit-and x 63)))

(define (growth-chain-06 [x : i64] [y : i64]) : i64
  (+ (growth-chain-07 (+ x 6) (bit-xor y 5)) (bit-and y 63)))

(define (growth-chain-05 [x : i64] [y : i64]) : i64
  (+ (growth-chain-06 (+ x 5) (bit-xor y 7)) (bit-and (+ x y) 63)))

(define (growth-chain-04 [x : i64] [y : i64]) : i64
  (+ (growth-chain-05 (+ x 4) (bit-xor y 11)) (bit-and (* x 3) 63)))

(define (growth-chain-03 [x : i64] [y : i64]) : i64
  (+ (growth-chain-04 (+ x 3) (bit-xor y 13)) (bit-and (* y 5) 63)))

(define (growth-chain-02 [x : i64] [y : i64]) : i64
  (+ (growth-chain-03 (+ x 2) (bit-xor y 17)) (bit-and (bit-xor x y) 63)))

(define (growth-chain-01 [x : i64] [y : i64]) : i64
  (+ (growth-chain-02 (+ x 1) (bit-xor y 19)) 23))

(define (growth-rec-deep [depth : i64] [a : i64] [b : i64]) : i64
  (if (<= depth 0)
    (growth-chain-01 a b)
    (let
      [step : i64 (bit-and (+ (* a 5) (+ b depth)) 4503599627370495)]
      [sub : i64 (growth-rec-deep (- depth 1) step (bit-xor b (+ depth 7)))]
      (bit-and (+ sub (bit-xor a depth)) 4503599627370495))))

;; ---- 5. Long arithmetic / CSE chain ----
(define (growth-arith-cse-chain [a : i64] [b : i64] [c : i64]) : i64
  (let
    [p0 : i64 (+ (* a 3) (* b 5))]
    [p1 : i64 (+ (* a 3) (* b 5))]
    [q0 : i64 (+ (* b 7) (* c 11))]
    [q1 : i64 (+ (* b 7) (* c 11))]
    [r0 : i64 (bit-xor (+ p0 q0) (+ p1 q1))]
    [s0 : i64 (+ (* p0 2) (* q0 3))]
    [s1 : i64 (+ (* p1 2) (* q1 3))]
    [t0 : i64 (bit-and (+ (* s0 5) (+ r0 17)) 4503599627370495)]
    [t1 : i64 (bit-and (+ (* s1 5) (+ r0 17)) 4503599627370495)]
    [u0 : i64 (+ (bit-xor t0 p0) (bit-xor t1 p1))]
    [u1 : i64 (+ (bit-xor t0 p0) (bit-xor t1 p1))]
    [v0 : i64 (bit-and (+ (* u0 3) (+ q0 c)) 4503599627370495)]
    [v1 : i64 (bit-and (+ (* u1 3) (+ q1 c)) 4503599627370495)]
    [w0 : i64 (bit-xor (+ v0 v1) (+ t0 s0))]
    [w1 : i64 (bit-xor (+ v0 v1) (+ t1 s1))]
    [x0 : i64 (bit-and (+ (* w0 7) (+ w1 31)) 4503599627370495)]
    [x1 : i64 (bit-and (+ (* w0 7) (+ w1 31)) 4503599627370495)]
    [y0 : i64 (+ (bit-xor x0 u0) (bit-xor x1 u1))]
    [z0 : i64 (bit-and (+ (* y0 5) (+ v0 (+ p0 q0))) 4503599627370495)]
    (bit-xor z0 (+ (shr x0 3) (shr y0 5)))))

;; ---- Driver and CLI entry ----
(define (run-growth [seed : i64]) : i64
  (let
    [h : i64 seed]
    (set! h (mix64 h (growth-checked-1024 seed)))
    (set! h (mix64 h (growth-wide-live-pressure (+ seed 19))))
    (set! h (mix64 h (growth-switch-64-diamond (+ seed 37))))
    (set! h (mix64 h (growth-rec-deep 12 (+ seed 5) (+ seed 11))))
    (set! h (mix64 h (growth-arith-cse-chain seed (+ seed 13) (+ seed 29))))
    h))

(define (main) : i64
  (let
    [argc : i64 (io.arg-count)]
    (if (or (< argc 2) (string.eq (& (io.arg 1)) "run"))
      (let
        [checksum : i64 (run-growth 23)]
        (io.print-format "growth_shapes={}\n" checksum)
        0)
      (begin
        (io.eprint "growth_shapes: unknown mode: {}\n" (io.arg 1))
        2))))