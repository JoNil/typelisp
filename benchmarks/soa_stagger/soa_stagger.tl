;# benchmarks/soa_stagger/soa_stagger.tl - L1D cache-set stagger benchmark for
;# `stdlib.soa` (#12940 Part 2).
;#
;# Measures 4-field (`Vec4`) and 16-field (`Vec16`) SoA update kernels across:
;# - 4f_512:       512 records, cap 1024, 1,000,000 rounds
;# - 4f_60k:       60,000 records, cap 65536, 8,000 rounds
;# - 16f_512:      512 records, cap 1024, 1,000,000 rounds
;# - 16f_60k:      60,000 records, cap 65536, 8,000 rounds
;# - 16f_grow_512: 513 records grown from `new` (cap 1024), 512 active, 1,000,000 rounds
;# - 16f_grow_60k: 60,000 records grown from `new` (cap 65536), 8,000 rounds
;#
;# Prints `<case> <ms> <checksum>` per case and exits 0.
(import stdlib.io)
(import stdlib.profile)
(import stdlib.soa)

(defstruct Vec4
  (f0 f32)
  (f1 f32)
  (f2 f32)
  (f3 f32))

(defstruct Vec16
  (f0 f32)
  (f1 f32)
  (f2 f32)
  (f3 f32)
  (f4 f32)
  (f5 f32)
  (f6 f32)
  (f7 f32)
  (f8 f32)
  (f9 f32)
  (f10 f32)
  (f11 f32)
  (f12 f32)
  (f13 f32)
  (f14 f32)
  (f15 f32))

(import (soa.soa Vec4) as vec4_soa)
(import (soa.soa Vec16) as vec16_soa)

(define (make-vec4 [i : i64]) : Vec4
  (let
    [b : f32 (cast (% i 17) : f32)]
    (Vec4
      (* b 0.0625)
      (* (+ b 1.0) 0.03125)
      (* (+ b 2.0) 0.015625)
      (* (+ b 3.0) 0.0078125))))

(define (make-vec16 [i : i64]) : Vec16
  (let
    [b : f32 (cast (% i 17) : f32)]
    (Vec16
      (* b 0.0625)
      (* (+ b 1.0) 0.03125)
      (* (+ b 2.0) 0.015625)
      (* (+ b 3.0) 0.0078125)
      (* (+ b 4.0) 0.00390625)
      (* (+ b 5.0) 0.001953125)
      (* (+ b 6.0) 0.0009765625)
      (* (+ b 7.0) 0.00048828125)
      (* (+ b 8.0) 0.00390625)
      (* (+ b 9.0) 0.001953125)
      (* (+ b 10.0) 0.0009765625)
      (* (+ b 11.0) 0.00048828125)
      (* (+ b 12.0) 0.00390625)
      (* (+ b 13.0) 0.001953125)
      (* (+ b 14.0) 0.0009765625)
      (* (+ b 15.0) 0.00048828125))))

(define (step-4f!
  [f0 : (&mut a (Slice f32))]
  [f1 : (&mut b (Slice f32))]
  [f2 : (&mut c (Slice f32))]
  [f3 : (&mut d (Slice f32))]
  [n : i64]
  [dt : f32]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref f0 i)
      (+
        (array-ref f0 i)
        (* dt (+ (array-ref f1 i) (+ (array-ref f2 i) (array-ref f3 i))))))))

(define (step-16f!
  [f0 : (&mut a0 (Slice f32))]
  [f1 : (&mut a1 (Slice f32))]
  [f2 : (&mut a2 (Slice f32))]
  [f3 : (&mut a3 (Slice f32))]
  [f4 : (&mut a4 (Slice f32))]
  [f5 : (&mut a5 (Slice f32))]
  [f6 : (&mut a6 (Slice f32))]
  [f7 : (&mut a7 (Slice f32))]
  [f8 : (&mut a8 (Slice f32))]
  [f9 : (&mut a9 (Slice f32))]
  [f10 : (&mut a10 (Slice f32))]
  [f11 : (&mut a11 (Slice f32))]
  [f12 : (&mut a12 (Slice f32))]
  [f13 : (&mut a13 (Slice f32))]
  [f14 : (&mut a14 (Slice f32))]
  [f15 : (&mut a15 (Slice f32))]
  [n : i64]
  [dt : f32]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref f0 i)
      (+
        (array-ref f0 i)
        (*
          dt
          (+
            (+
              (+ (array-ref f1 i) (array-ref f2 i))
              (+ (array-ref f3 i) (array-ref f4 i)))
            (+
              (+
                (+ (array-ref f5 i) (array-ref f6 i))
                (+ (array-ref f7 i) (array-ref f8 i)))
              (+
                (+
                  (+ (array-ref f9 i) (array-ref f10 i))
                  (+ (array-ref f11 i) (array-ref f12 i)))
                (+ (+ (array-ref f13 i) (array-ref f14 i)) (array-ref f15 i))))))))))

(define (checksum-f32 [xs : (& s (Slice f32))] [n : i64]) : i64
  (let
    [acc : f64 0.0]
    [i : i64 0]
    (while (< i n)
      (set! acc (+ acc (cast (array-ref xs i) : f64)))
      (set! i (+ i 1)))
    (cast (* acc 1000.0) : i64)))

(define (report-case [name : (& s str)] [elapsed-us : i64] [chk : i64]) : unit
  (let
    [whole : i64 (/ elapsed-us 1000)]
    [frac : i64 (% elapsed-us 1000)]
    [pad : String
      (if (< frac 10)
        "00"
        (if (< frac 100)
          "0"
          ""))]
    (io.println "{} {}.{}{} {}" name whole pad frac chk)))

(define (elapsed-us [t0 : i64] [t1 : i64] [tps : i64]) : i64
  (if (<= tps 0)
    0
    (/ (* (- t1 t0) 1000000) tps)))

(define (run-4f
  [name : (& s str)]
  [n : i64]
  [cap : i64]
  [rounds : i64]
  [tps : i64]) : unit
  (let
    [t : vec4_soa.Soa (vec4_soa.with-capacity cap)]
    [i : i64 0]
    (while (< i n)
      (vec4_soa.push! t (make-vec4 i))
      (set! i (+ i 1)))
    (let
      [t0 : i64 (profile.now-ticks)]
      [v : (vec4_soa.ViewsMut t) (vec4_soa.views-mut (&mut t))]
      [r : i64 0]
      (while (< r rounds)
        (step-4f! v.f0 v.f1 v.f2 v.f3 n 0.000125)
        (set! r (+ r 1)))
      (let
        [t1 : i64 (profile.now-ticks)]
        [chk : i64 (checksum-f32 (vec4_soa.f0-view (& t)) n)]
        (report-case name (elapsed-us t0 t1 tps) chk)))))

(define (run-16f
  [name : (& s str)]
  [n : i64]
  [fill : i64]
  [cap : i64]
  [grow-from-new : bool]
  [rounds : i64]
  [tps : i64]) : unit
  (let
    [t : vec16_soa.Soa
      (if grow-from-new
        (vec16_soa.new)
        (vec16_soa.with-capacity cap))]
    [i : i64 0]
    (while (< i fill)
      (vec16_soa.push! t (make-vec16 i))
      (set! i (+ i 1)))
    (let
      [t0 : i64 (profile.now-ticks)]
      [v : (vec16_soa.ViewsMut t) (vec16_soa.views-mut (&mut t))]
      [r : i64 0]
      (while (< r rounds)
        (step-16f!
          v.f0
          v.f1
          v.f2
          v.f3
          v.f4
          v.f5
          v.f6
          v.f7
          v.f8
          v.f9
          v.f10
          v.f11
          v.f12
          v.f13
          v.f14
          v.f15
          n
          0.000125)
        (set! r (+ r 1)))
      (let
        [t1 : i64 (profile.now-ticks)]
        [chk : i64 (checksum-f32 (vec16_soa.f0-view (& t)) n)]
        (report-case name (elapsed-us t0 t1 tps) chk)))))

(define (main) : i64
  (let
    [tps : i64 (profile.ticks-per-second)]
    ;; Runtime-opaque extra round (0 with no CLI args) defeats constant folding.
    [extra : i64 (- (io.arg-count) 1)]
    [r-small : i64 (+ 1000000 extra)]
    [r-large : i64 (+ 8000 extra)]
    (run-4f "4f_512" 512 1024 r-small tps)
    (run-4f "4f_60k" 60000 65536 r-large tps)
    (run-16f "16f_512" 512 512 1024 false r-small tps)
    (run-16f "16f_60k" 60000 60000 65536 false r-large tps)
    ;; 513 pushes from `new` double capacity 4 -> ... -> 1024; kernel iterates 512.
    (run-16f "16f_grow_512" 512 513 0 true r-small tps)
    (run-16f "16f_grow_60k" 60000 60000 0 true r-large tps)
    0))