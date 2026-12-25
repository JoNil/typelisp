;; Staggered single-backing SoA storage tests (#12940 Part 2):
;; logical capacity, tight packing for narrow tables (`< 8` columns), L1D set
;; staggering across 8- and 16-column wide tables (including growth from `new`),
;; alignment for all 12 scalar types at small and large sizes, single-column
;; and reserved-field-name structs, zero-init, arena reclamation, and
;; differential parity against a plain AoS array.
(import stdlib.arena)
(import stdlib.profile)
(import stdlib.soa)

(defstruct Vec4
  (a f32)
  (b f32)
  (c f32)
  (d f32))

(defstruct Vec8
  (f0 f32)
  (f1 f32)
  (f2 f32)
  (f3 f32)
  (f4 f32)
  (f5 f32)
  (f6 f32)
  (f7 f32))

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

;; All 12 supported scalar types (44 raw bytes per record).
(defstruct AllScalars
  (s-i8 i8)
  (s-u8 u8)
  (s-bool bool)
  (s-char char)
  (s-i16 i16)
  (s-u16 u16)
  (s-i32 i32)
  (s-u32 u32)
  (s-f32 f32)
  (s-i64 i64)
  (s-u64 u64)
  (s-f64 f64))

(defstruct Solo
  (v f32))

(defstruct ClashNames
  (backing i64)
  (len f32)
  (col-0 u16))

(import (soa.soa Vec4) as vec4_soa)
(import (soa.soa Vec8) as vec8_soa)
(import (soa.soa Vec16) as vec16_soa)
(import (soa.soa AllScalars) as all_soa)
(import (soa.soa Solo) as solo_soa)
(import (soa.soa ClashNames) as clash_soa)

(define (make-vec8 [i : i64]) : Vec8
  (let
    [b : f32 (cast i : f32)]
    (Vec8
      b
      (+ b 1.0)
      (+ b 2.0)
      (+ b 3.0)
      (+ b 4.0)
      (+ b 5.0)
      (+ b 6.0)
      (+ b 7.0))))

(define (make-vec16 [i : i64]) : Vec16
  (let
    [b : f32 (cast i : f32)]
    (Vec16
      b
      (+ b 1.0)
      (+ b 2.0)
      (+ b 3.0)
      (+ b 4.0)
      (+ b 5.0)
      (+ b 6.0)
      (+ b 7.0)
      (+ b 8.0)
      (+ b 9.0)
      (+ b 10.0)
      (+ b 11.0)
      (+ b 12.0)
      (+ b 13.0)
      (+ b 14.0)
      (+ b 15.0))))

(define (make-all [i : i64]) : AllScalars
  (AllScalars
    (cast (- (% i 127) 63) : i8)
    (cast (% (+ i 17) 251) : u8)
    (= (% i 2) 0)
    (cast (+ 65 (% i 26)) : char)
    (cast (- (% (* i 7) 1000) 500) : i16)
    (cast (% (* i 13) 65000) : u16)
    (cast (- (* i 19) 1000) : i32)
    (cast (+ (* i 23) 7) : u32)
    (cast (* i 3) : f32)
    (- (* i 1009) 50000)
    (cast (+ (* i 2027) 11) : u64)
    (cast (* i 5) : f64)))

(define (all-same? [a : AllScalars] [b : AllScalars]) : bool
  (and
    (= a.s-i8 b.s-i8)
    (= a.s-u8 b.s-u8)
    (= a.s-bool b.s-bool)
    (= a.s-char b.s-char)
    (= a.s-i16 b.s-i16)
    (= a.s-u16 b.s-u16)
    (= a.s-i32 b.s-i32)
    (= a.s-u32 b.s-u32)
    (= a.s-f32 b.s-f32)
    (= a.s-i64 b.s-i64)
    (= a.s-u64 b.s-u64)
    (= a.s-f64 b.s-f64)))

(define (slice-f32-addr [s : (& s (Slice f32))]) : u64
  (unsafe
    (ptr-read (ptr-cast (ptr-addr-of s) : (Ptr u64)))))

;; Verify all 8 column bases are 64-byte aligned and land on 8 distinct
;; `addr mod 4096` L1D sets.
(define (check-vec8-stagger [s : (& s vec8_soa.Soa)]) : bool
  (let
    [v : (vec8_soa.Views s) (vec8_soa.views s)]
    [addrs : (Array u64 8)
      (array
        (slice-f32-addr v.f0)
        (slice-f32-addr v.f1)
        (slice-f32-addr v.f2)
        (slice-f32-addr v.f3)
        (slice-f32-addr v.f4)
        (slice-f32-addr v.f5)
        (slice-f32-addr v.f6)
        (slice-f32-addr v.f7))]
    [ok : bool true]
    [i : i64 0]
    (while (< i 8)
      (let
        [a : u64 (array-ref addrs i)]
        [mod-a : u64 (bit-and a (cast 4095 : u64))]
        [j : i64 (+ i 1)]
        (when (!= (bit-and a (cast 63 : u64)) (cast 0 : u64)) (set! ok false))
        (while (< j 8)
          (let
            [mod-b : u64 (bit-and (array-ref addrs j) (cast 4095 : u64))]
            (when (= mod-a mod-b) (set! ok false)))
          (set! j (+ j 1))))
      (set! i (+ i 1)))
    ok))

;; Verify narrow tables (`< 8` columns) pack tightly at 8-byte offsets without
;; stagger padding even above the 4096B raw threshold.
(define (test-narrow-tight) : bool
  (let
    [k1 : vec4_soa.Soa (vec4_soa.with-capacity 1024)]
    [k64 : vec4_soa.Soa (vec4_soa.with-capacity 65536)]
    [grown : vec4_soa.Soa (vec4_soa.new)]
    [ok : bool true]
    (vec4_soa.push! k1 (Vec4 1.0 2.0 3.0 4.0))
    (vec4_soa.push! k64 (Vec4 5.0 6.0 7.0 8.0))
    (let
      [i : i64 0]
      (while (< i 513)
        (vec4_soa.push! grown (Vec4 (cast i : f32) 1.0 2.0 3.0))
        (set! i (+ i 1))))
    (let
      [v1 : (vec4_soa.Views k1) (vec4_soa.views (& k1))]
      [a1 : u64 (slice-f32-addr v1.a)]
      [b1 : u64 (slice-f32-addr v1.b)]
      [c1 : u64 (slice-f32-addr v1.c)]
      [d1 : u64 (slice-f32-addr v1.d)]
      (unless
        (and
          (= (vec4_soa.capacity (& k1)) 1024)
          (= (- b1 a1) (cast 4096 : u64))
          (= (- c1 b1) (cast 4096 : u64))
          (= (- d1 c1) (cast 4096 : u64)))
        (set! ok false)))
    (let
      [v64 : (vec4_soa.Views k64) (vec4_soa.views (& k64))]
      [a64 : u64 (slice-f32-addr v64.a)]
      [b64 : u64 (slice-f32-addr v64.b)]
      [c64 : u64 (slice-f32-addr v64.c)]
      [d64 : u64 (slice-f32-addr v64.d)]
      (unless
        (and
          (= (vec4_soa.capacity (& k64)) 65536)
          (= (- b64 a64) (cast 262144 : u64))
          (= (- c64 b64) (cast 262144 : u64))
          (= (- d64 c64) (cast 262144 : u64)))
        (set! ok false)))
    (let
      [vg : (vec4_soa.Views grown) (vec4_soa.views (& grown))]
      [ag : u64 (slice-f32-addr vg.a)]
      [bg : u64 (slice-f32-addr vg.b)]
      [cg : u64 (slice-f32-addr vg.c)]
      [dg : u64 (slice-f32-addr vg.d)]
      (unless
        (and
          (= (vec4_soa.capacity (& grown)) 1024)
          (= (- bg ag) (cast 4096 : u64))
          (= (- cg bg) (cast 4096 : u64))
          (= (- dg cg) (cast 4096 : u64)))
        (set! ok false)))
    ok))

;; Verify 8-column tables pack tightly at `<= 4096` raw bytes and stagger
;; across 8 distinct L1D sets at cap 1024, cap 65536, and grown from `new`.
(define (test-vec8-stagger) : bool
  (let
    [small : vec8_soa.Soa (vec8_soa.with-capacity 128)]
    [edge : vec8_soa.Soa (vec8_soa.with-capacity 129)]
    [k1 : vec8_soa.Soa (vec8_soa.with-capacity 1024)]
    [k64 : vec8_soa.Soa (vec8_soa.with-capacity 65536)]
    [grown : vec8_soa.Soa (vec8_soa.new)]
    [ok : bool true]
    [i : i64 0]
    (vec8_soa.push! small (make-vec8 1))
    (vec8_soa.push! edge (make-vec8 2))
    (vec8_soa.push! k1 (make-vec8 3))
    (vec8_soa.push! k64 (make-vec8 4))
    (let
      [vs : (vec8_soa.Views small) (vec8_soa.views (& small))]
      (unless
        (= (- (slice-f32-addr vs.f1) (slice-f32-addr vs.f0)) (cast 512 : u64))
        (set! ok false)))
    (unless
      (and
        (= (vec8_soa.capacity (& edge)) 129)
        (check-vec8-stagger (& edge))
        (= (vec8_soa.capacity (& k1)) 1024)
        (check-vec8-stagger (& k1))
        (= (vec8_soa.capacity (& k64)) 65536)
        (check-vec8-stagger (& k64)))
      (set! ok false))
    (while (< i 1024)
      (vec8_soa.push! grown (make-vec8 i))
      (set! i (+ i 1)))
    (unless
      (and
        (= (vec8_soa.len (& grown)) 1024)
        (= (vec8_soa.capacity (& grown)) 1024)
        (check-vec8-stagger (& grown)))
      (set! ok false))
    (while (< i 60000)
      (vec8_soa.push! grown (make-vec8 i))
      (set! i (+ i 1)))
    (unless
      (and
        (= (vec8_soa.len (& grown)) 60000)
        (= (vec8_soa.capacity (& grown)) 65536)
        (check-vec8-stagger (& grown))
        (= (vec8_soa.get (& grown) 59999).f7 60006.0))
      (set! ok false))
    ok))

;; Verify all 16 column bases are 64-byte aligned and land on 16 distinct
;; `addr mod 4096` L1D sets.
(define (check-vec16-stagger [s : (& s vec16_soa.Soa)]) : bool
  (let
    [v : (vec16_soa.Views s) (vec16_soa.views s)]
    [addrs : (Array u64 16)
      (array
        (slice-f32-addr v.f0)
        (slice-f32-addr v.f1)
        (slice-f32-addr v.f2)
        (slice-f32-addr v.f3)
        (slice-f32-addr v.f4)
        (slice-f32-addr v.f5)
        (slice-f32-addr v.f6)
        (slice-f32-addr v.f7)
        (slice-f32-addr v.f8)
        (slice-f32-addr v.f9)
        (slice-f32-addr v.f10)
        (slice-f32-addr v.f11)
        (slice-f32-addr v.f12)
        (slice-f32-addr v.f13)
        (slice-f32-addr v.f14)
        (slice-f32-addr v.f15))]
    [ok : bool true]
    [i : i64 0]
    (while (< i 16)
      (let
        [a : u64 (array-ref addrs i)]
        [mod-a : u64 (bit-and a (cast 4095 : u64))]
        [j : i64 (+ i 1)]
        (when (!= (bit-and a (cast 63 : u64)) (cast 0 : u64)) (set! ok false))
        (while (< j 16)
          (let
            [mod-b : u64 (bit-and (array-ref addrs j) (cast 4095 : u64))]
            (when (= mod-a mod-b) (set! ok false)))
          (set! j (+ j 1))))
      (set! i (+ i 1)))
    ok))

;; Test logical capacity across 0, 4, 1024, 65536, and post-growth.
(define (test-capacity) : bool
  (let
    [z : vec16_soa.Soa (vec16_soa.with-capacity 0)]
    [n : vec16_soa.Soa (vec16_soa.new)]
    [k1 : vec16_soa.Soa (vec16_soa.with-capacity 1024)]
    [k64 : vec16_soa.Soa (vec16_soa.with-capacity 65536)]
    [ok : bool true]
    (unless
      (and (= (vec16_soa.capacity (& z)) 0) (= (vec16_soa.len (& z)) 0))
      (set! ok false))
    (unless
      (and (= (vec16_soa.capacity (& n)) 4) (= (vec16_soa.len (& n)) 0))
      (set! ok false))
    (unless
      (and (= (vec16_soa.capacity (& k1)) 1024) (= (vec16_soa.len (& k1)) 0))
      (set! ok false))
    (unless
      (and (= (vec16_soa.capacity (& k64)) 65536) (= (vec16_soa.len (& k64)) 0))
      (set! ok false))
    ;; Push 1 record into pre-allocated tables to inspect column addresses.
    (vec16_soa.push! k1 (make-vec16 1))
    (vec16_soa.push! k64 (make-vec16 2))
    (unless
      (and (check-vec16-stagger (& k1)) (check-vec16-stagger (& k64)))
      (set! ok false))
    ;; Push 5 records into `new` (4 -> 8).
    (let
      [i : i64 0]
      (while (< i 5)
        (vec16_soa.push! n (make-vec16 i))
        (set! i (+ i 1))))
    (unless
      (and (= (vec16_soa.len (& n)) 5) (= (vec16_soa.capacity (& n)) 8))
      (set! ok false))
    ok))

;; Test growth from `new` to 1024 and 60,000 keeps distinct `addr mod 4096`.
(define (test-growth-stagger) : bool
  (let
    [t : vec16_soa.Soa (vec16_soa.new)]
    [i : i64 0]
    [ok : bool true]
    (while (< i 1024)
      (vec16_soa.push! t (make-vec16 i))
      (set! i (+ i 1)))
    (unless
      (and
        (= (vec16_soa.len (& t)) 1024)
        (= (vec16_soa.capacity (& t)) 1024)
        (check-vec16-stagger (& t)))
      (set! ok false))
    (while (< i 60000)
      (vec16_soa.push! t (make-vec16 i))
      (set! i (+ i 1)))
    (unless
      (and
        (= (vec16_soa.len (& t)) 60000)
        (= (vec16_soa.capacity (& t)) 65536)
        (check-vec16-stagger (& t)))
      (set! ok false))
    ;; Spot-check records across growth boundaries.
    (unless
      (and
        (= (vec16_soa.get (& t) 0).f0 0.0)
        (= (vec16_soa.get (& t) 0).f15 15.0)
        (= (vec16_soa.get (& t) 1023).f7 1030.0)
        (= (vec16_soa.get (& t) 59999).f15 60014.0))
      (set! ok false))
    ok))

;; Check alignment for all 12 scalar types at small (`<= 4096`) and large
;; (`> 4096`) capacities, plus distinct L1D sets when staggered.
(define (check-all-scalars-layout [cap : i64] [expect-stagger : bool]) : bool
  (let
    [t : all_soa.Soa (all_soa.with-capacity cap)]
    [i : i64 0]
    [ok : bool (= (all_soa.capacity (& t)) cap)]
    (while (< i cap)
      (all_soa.push! t (make-all i))
      (set! i (+ i 1)))
    (let
      [v : (all_soa.Views t) (all_soa.views (& t))]
      [addrs : (Array u64 12)
        (array
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-i8) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-u8) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-bool) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-char) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-i16) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-u16) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-i32) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-u32) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-f32) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-i64) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-u64) : (Ptr u64))))
          (unsafe
            (ptr-read (ptr-cast (ptr-addr-of v.s-f64) : (Ptr u64)))))]
      [align-mask : u64
        (if expect-stagger
          (cast 63 : u64)
          (cast 7 : u64))]
      [k : i64 0]
      (while (< k 12)
        (let
          [a : u64 (array-ref addrs k)]
          (when (!= (bit-and a align-mask) (cast 0 : u64)) (set! ok false))
          (when
            expect-stagger
            (let
              [mod-a : u64 (bit-and a (cast 4095 : u64))]
              [j : i64 (+ k 1)]
              (while (< j 12)
                (when
                  (= mod-a (bit-and (array-ref addrs j) (cast 4095 : u64)))
                  (set! ok false))
                (set! j (+ j 1))))))
        (set! k (+ k 1))))
    ;; Verify every stored record round-trips.
    (set! i 0)
    (while (< i cap)
      (unless (all-same? (all_soa.get (& t) i) (make-all i)) (set! ok false))
      (set! i (+ i 1)))
    ok))

;; Zero-init `(make-array Soa 1)` starts at len 0, cap 0, empty views, and
;; grows `0 -> 4` on first `push!`.
(define (test-zero-init) : bool
  (let
    [slot : (Array vec4_soa.Soa 1) (make-array vec4_soa.Soa 1)]
    [ok : bool true]
    (unless
      (and
        (= (vec4_soa.len (& (array-ref slot 0))) 0)
        (= (vec4_soa.capacity (& (array-ref slot 0))) 0)
        (= (length (vec4_soa.a-view (& (array-ref slot 0)))) 0)
        (= (length (vec4_soa.d-view (& (array-ref slot 0)))) 0))
      (set! ok false))
    (vec4_soa.push! (array-ref slot 0) (Vec4 1.0 2.0 3.0 4.0))
    (unless
      (and
        (= (vec4_soa.len (& (array-ref slot 0))) 1)
        (= (vec4_soa.capacity (& (array-ref slot 0))) 4)
        (= (vec4_soa.get (& (array-ref slot 0)) 0).d 4.0))
      (set! ok false))
    (let
      [i : i64 1]
      (while (< i 5)
        (vec4_soa.push! (array-ref slot 0) (Vec4 (cast i : f32) 0.0 0.0 9.0))
        (set! i (+ i 1))))
    (unless
      (and
        (= (vec4_soa.len (& (array-ref slot 0))) 5)
        (= (vec4_soa.capacity (& (array-ref slot 0))) 8))
      (set! ok false))
    ok))

;; Single-column struct and reserved internal field names (`backing`, `len`,
;; `col-0`) compile and behave cleanly.
(define (test-solo-and-clash) : bool
  (let
    [solo-small : solo_soa.Soa (solo_soa.with-capacity 7)]
    [solo-large : solo_soa.Soa (solo_soa.with-capacity 2048)]
    [clash : clash_soa.Soa (clash_soa.with-capacity 256)]
    [ok : bool true]
    [i : i64 0]
    (while (< i 7)
      (solo_soa.push! solo-small (Solo (cast i : f32)))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i 2048)
      (solo_soa.push! solo-large (Solo (cast (* i 2) : f32)))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i 256)
      (clash_soa.push! clash (ClashNames (* i 3) (cast i : f32) (cast i : u16)))
      (set! i (+ i 1)))
    (unless
      (and
        (= (solo_soa.capacity (& solo-small)) 7)
        (= (solo_soa.capacity (& solo-large)) 2048)
        (= (solo_soa.get (& solo-large) 2047).v 4094.0)
        (= (clash_soa.len (& clash)) 256)
        (= (clash_soa.capacity (& clash)) 256)
        (= (array-ref (clash_soa.backing-view (& clash)) 100) 300)
        (= (array-ref (clash_soa.len-view (& clash)) 100) 100.0)
        (= (array-ref (clash_soa.col-0-view (& clash)) 100) (cast 100 : u16)))
      (set! ok false))
    ok))

;; Verify `with-arena` and `in-arena` allocate and reclaim cleanly.
(define (test-arenas) : bool
  (let
    [live-before : i64 (profile.alloc-live)]
    [scoped-ok : bool
      (with-arena
        scratch
        (let
          [t : vec16_soa.Soa (vec16_soa.new)]
          [i : i64 0]
          (while (< i 512)
            (vec16_soa.push! t (make-vec16 i))
            (set! i (+ i 1)))
          (and
            (= (vec16_soa.len (& t)) 512)
            (= (vec16_soa.capacity (& t)) 512)
            (check-vec16-stagger (& t))
            (> (profile.alloc-live) live-before))))]
    [live-after-scoped : i64 (profile.alloc-live)]
    [owner : arena.Arena (arena.make)]
    [owned-ok : bool
      (in-arena
        owner
        (let
          [t : vec16_soa.Soa (vec16_soa.with-capacity 1024)]
          [i : i64 0]
          (while (< i 128)
            (vec16_soa.push! t (make-vec16 i))
            (set! i (+ i 1)))
          (and
            (= (vec16_soa.capacity (& t)) 1024)
            (check-vec16-stagger (& t))
            (= (vec16_soa.get (& t) 127).f15 142.0))))]
    (arena.destroy-safe! owner)
    (and scoped-ok owned-ok (= live-after-scoped live-before))))

;; Differential check against a plain AoS array across tight->staggered growth,
;; `set!`, `extend-from-slice!`, `views-mut`, and `copy-to-slice!`.
(define (test-differential) : bool
  (let
    [aos : (Array AllScalars 200) (make-array AllScalars 200)]
    [out : (Array AllScalars 200) (make-array AllScalars 200)]
    [table : all_soa.Soa (all_soa.new)]
    [i : i64 0]
    [ok : bool true]
    ;; Seed first 120 via `push!` (crosses 4096B threshold at 94 records).
    (while (< i 120)
      (let
        [r : AllScalars (make-all i)]
        (set! (array-ref aos i) r)
        (all_soa.push! table r))
      (set! i (+ i 1)))
    ;; Seed remaining 80 via `extend-from-slice!` (reserves once up front).
    (while (< i 200)
      (set! (array-ref aos i) (make-all i))
      (set! i (+ i 1)))
    (all_soa.extend-from-slice! table (slice-view aos 120 80))
    ;; Mutate via `set!` on both.
    (let
      [rep : AllScalars (make-all 777)]
      (set! (array-ref aos 55) rep)
      (all_soa.set! table 55 rep))
    ;; Mutate via `views-mut` and mirror in AoS.
    (let
      [vm : (all_soa.ViewsMut table) (all_soa.views-mut (&mut table))]
      (set! (array-ref vm.s-i64 150) -999999)
      (set! (array-ref vm.s-f32 150) 123.5)
      (let
        [cur : AllScalars (array-ref aos 150)]
        (set! cur.s-i64 -999999)
        (set! cur.s-f32 123.5)
        (set! (array-ref aos 150) cur)))
    ;; Copy back and compare element by element.
    (all_soa.copy-to-slice! (& table) (slice-mut-view out 0 200))
    (set! i 0)
    (while (< i 200)
      (unless
        (and
          (all-same? (all_soa.get (& table) i) (array-ref aos i))
          (all-same? (array-ref out i) (array-ref aos i)))
        (set! ok false))
      (set! i (+ i 1)))
    ok))

(define (main) : i64
  (unless (test-capacity) (return 1))
  (unless (test-growth-stagger) (return 2))
  ;; 3 * 44 = 132 <= 4096 (tight), 93 * 44 = 4092 <= 4096 (tight boundary).
  (unless (check-all-scalars-layout 3 false) (return 3))
  (unless (check-all-scalars-layout 93 false) (return 4))
  ;; 94 * 44 = 4136 > 4096 (staggered boundary), 256 * 44 = 11264 (staggered).
  (unless (check-all-scalars-layout 94 true) (return 5))
  (unless (check-all-scalars-layout 256 true) (return 6))
  (unless (test-zero-init) (return 7))
  (unless (test-solo-and-clash) (return 8))
  (unless (test-arenas) (return 9))
  (unless (test-differential) (return 10))
  (unless (test-narrow-tight) (return 11))
  (unless (test-vec8-stagger) (return 12))
  42)