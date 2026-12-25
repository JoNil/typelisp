;; Nested Copy structs and small fixed arrays in `stdlib.soa` (#12940 Part 1):
;; - `Particle(pos: Vec3, mass: f32)` full API, views, zero-init, growth, AoS parity
;; - 2- and 3-level nested structs, 1D/2D fixed arrays, array of structs, `(Array u8 16)`
;; - Wide nested record (>= 8 leaf columns) verifying L1D cache-set staggering across growth
;; - Name edge cases: `len`/`cap`/`capacity`/`backing`, `x`/`x-view`/`x-view-mut`,
;;   nested `a.view` -> `a-view`, nested `inner.len` next to `len`
;; - All three 64-column worst-case shapes (`Deep64` 4x4x4, `ArrStruct64` `(Array Vec4 16)`,
;;   `Mat64` `(Array (Array f32 8) 8)`) with push!/get/set!/growth/extend/copy-to-slice!
(import stdlib.soa)

(defstruct Vec3
  (x f32)
  (y f32)
  (z f32))

(defstruct Particle
  (pos Vec3)
  (mass f32))

(defstruct Pose
  (origin Vec3)
  (dir Vec3))

(defstruct Rig
  (pose Pose)
  (uv (Array f32 2))
  (verts (Array Vec3 2))
  (m (Array (Array f32 2) 2))
  (tag (Array u8 16)))

;; Wide nested record: 9 leaf columns (>= 8) triggers L1D set staggering > 4096 B.
(defstruct Body
  (pos Vec3)
  (vel Vec3)
  (acc Vec3))

;; Name edge cases: reserved-looking column names, view-suffix siblings,
;; nested `a.view` -> `a-view`, and nested `inner.len` beside top-level `len`.
(defstruct ViewLeaf
  (view f32))

(defstruct LenLeaf
  (len i64))

(defstruct EdgeNames
  (len i64)
  (cap i64)
  (capacity i64)
  (backing i64)
  (x f32)
  (x-view f32)
  (x-view-mut f32)
  (a ViewLeaf)
  (inner LenLeaf))

;; All three worst-case 64-column shapes.
(defstruct Vec4
  (x f32)
  (y f32)
  (z f32)
  (w f32))

(defstruct Mid4
  (a Vec4)
  (b Vec4)
  (c Vec4)
  (d Vec4))

(defstruct Deep64
  (m0 Mid4)
  (m1 Mid4)
  (m2 Mid4)
  (m3 Mid4))

(defstruct ArrStruct64
  (items (Array Vec4 16)))

(defstruct Mat64
  (grid (Array (Array f32 8) 8)))

(import (soa.soa Particle) as particle_soa)
(import (soa.soa Rig) as rig_soa)
(import (soa.soa Body) as body_soa)
(import (soa.soa EdgeNames) as edge_soa)
(import (soa.soa Deep64) as deep_soa)
(import (soa.soa ArrStruct64) as arr_soa)
(import (soa.soa Mat64) as mat_soa)

(define (make-particle [i : i64]) : Particle
  (let
    [f : f32 (cast i : f32)]
    (Particle (Vec3 f (+ f 0.25) (+ f 0.5)) (+ f 1.0))))

(define (particle-eq? [a : Particle] [b : Particle]) : bool
  (and
    (= a.pos.x b.pos.x)
    (= a.pos.y b.pos.y)
    (= a.pos.z b.pos.z)
    (= a.mass b.mass)))

(define (check-particle) : bool
  (let
    [ps : particle_soa.Soa (particle_soa.with-capacity 0)]
    [zarr : (Array particle_soa.Soa 1) (make-array particle_soa.Soa 1)]
    [aos : (Array Particle 20) (make-array Particle 20)]
    [out : (Array Particle 20) (make-array Particle 20)]
    [ok : bool
      (and
        (= (particle_soa.len (& ps)) 0)
        (= (particle_soa.capacity (& ps)) 0)
        (= (particle_soa.len (& (array-ref zarr 0))) 0)
        (= (particle_soa.capacity (& (array-ref zarr 0))) 0))]
    [i : i64 0]
    (while (< i 20)
      (let
        [p : Particle (make-particle i)]
        (particle_soa.push! ps p)
        (set! (array-ref aos i) p))
      (set! i (+ i 1)))
    (unless
      (and
        (= (particle_soa.len (& ps)) 20)
        (>= (particle_soa.capacity (& ps)) 20))
      (set! ok false))
    (particle_soa.set! ps 7 (Particle (Vec3 9.0 8.0 7.0) 6.0))
    (set! (array-ref aos 7) (Particle (Vec3 9.0 8.0 7.0) 6.0))
    (let
      [ms (particle_soa.mass-view-mut (&mut ps))]
      (set! (array-ref ms 3) 99.5))
    (set! (array-ref aos 3).mass 99.5)
    (let
      [vm : (particle_soa.ViewsMut ps) (particle_soa.views-mut (&mut ps))]
      (set! (array-ref vm.pos-y 4) -12.5))
    (set! (array-ref aos 4).pos.y -12.5)
    (let
      [px (particle_soa.pos-x-view (& ps))]
      [vs : (particle_soa.Views ps) (particle_soa.views (& ps))]
      (set! i 0)
      (while (< i 20)
        (let
          [g : Particle (particle_soa.get (& ps) i)]
          [e : Particle (array-ref aos i)]
          (unless
            (and
              (particle-eq? g e)
              (= (array-ref px i) e.pos.x)
              (= (array-ref vs.pos-z i) e.pos.z)
              (= (array-ref vs.mass i) e.mass))
            (set! ok false)))
        (set! i (+ i 1))))
    (let
      [ps2 : particle_soa.Soa (particle_soa.with-capacity 0)]
      (particle_soa.extend-from-slice! ps2 (slice-view aos 0 20))
      (particle_soa.copy-to-slice! (& ps2) (slice-mut-view out 0 20))
      (set! i 0)
      (while (< i 20)
        (unless
          (and
            (particle-eq? (particle_soa.get (& ps2) i) (array-ref aos i))
            (particle-eq? (array-ref out i) (array-ref aos i)))
          (set! ok false))
        (set! i (+ i 1))))
    ok))

(define (make-rig [k : i64]) : Rig
  (let
    [r : Rig (array-ref (make-array Rig 1) 0)]
    [b : f32 (cast (* k 10) : f32)]
    [t : i64 0]
    (set!
      r.pose
      (Pose (Vec3 b (+ b 1.0) (+ b 2.0)) (Vec3 (+ b 3.0) (+ b 4.0) (+ b 5.0))))
    (set! (array-ref r.uv 0) (+ b 0.25))
    (set! (array-ref r.uv 1) (+ b 0.75))
    (set! (array-ref r.verts 0) (Vec3 (+ b 6.0) (+ b 7.0) (+ b 8.0)))
    (set! (array-ref r.verts 1) (Vec3 (+ b 9.0) (+ b 10.0) (+ b 11.0)))
    (set! (array-ref (array-ref r.m 0) 0) (+ b 12.0))
    (set! (array-ref (array-ref r.m 0) 1) (+ b 13.0))
    (set! (array-ref (array-ref r.m 1) 0) (+ b 14.0))
    (set! (array-ref (array-ref r.m 1) 1) (+ b 15.0))
    (while (< t 16)
      (set! (array-ref r.tag t) (cast (% (+ (* k 17) t) 251) : u8))
      (set! t (+ t 1)))
    r))

(define (check-rig) : bool
  (let
    [rs : rig_soa.Soa (rig_soa.new)]
    [ok : bool true]
    [i : i64 0]
    (while (< i 9)
      (rig_soa.push! rs (make-rig i))
      (set! i (+ i 1)))
    (let
      [g : Rig (rig_soa.get (& rs) 6)]
      [e : Rig (make-rig 6)]
      (unless
        (and
          (= g.pose.origin.x e.pose.origin.x)
          (= g.pose.dir.z e.pose.dir.z)
          (= (array-ref g.uv 1) (array-ref e.uv 1))
          (= (array-ref g.verts 1).y (array-ref e.verts 1).y)
          (= (array-ref (array-ref g.m 1) 0) (array-ref (array-ref e.m 1) 0))
          (= (array-ref g.tag 15) (array-ref e.tag 15))
          (= (array-ref (rig_soa.pose-origin-x-view (& rs)) 6) e.pose.origin.x)
          (= (array-ref (rig_soa.uv-1-view (& rs)) 6) (array-ref e.uv 1))
          (=
            (array-ref (rig_soa.verts-1-y-view (& rs)) 6)
            (array-ref e.verts 1).y)
          (=
            (array-ref (rig_soa.m-1-0-view (& rs)) 6)
            (array-ref (array-ref e.m 1) 0))
          (= (array-ref (rig_soa.tag-15-view (& rs)) 6) (array-ref e.tag 15)))
        (set! ok false)))
    ok))

(define (slice-f32-addr [s : (& s (Slice f32))]) : u64
  (unsafe
    (ptr-read (ptr-cast (ptr-addr-of s) : (Ptr u64)))))

;; Wide nested record (>= 8 leaf columns) must stagger L1D cache sets once > 4096 B.
(define (check-wide-stagger) : bool
  (let
    [bs : body_soa.Soa (body_soa.new)]
    [i : i64 0]
    (while (< i 1025)
      (let
        [f : f32 (cast i : f32)]
        (body_soa.push!
          bs
          (Body
            (Vec3 f (+ f 1.0) (+ f 2.0))
            (Vec3 (+ f 3.0) (+ f 4.0) (+ f 5.0))
            (Vec3 (+ f 6.0) (+ f 7.0) (+ f 8.0)))))
      (set! i (+ i 1)))
    (let
      [v : (body_soa.Views bs) (body_soa.views (& bs))]
      [addrs : (Array u64 9)
        (array
          (slice-f32-addr v.pos-x)
          (slice-f32-addr v.pos-y)
          (slice-f32-addr v.pos-z)
          (slice-f32-addr v.vel-x)
          (slice-f32-addr v.vel-y)
          (slice-f32-addr v.vel-z)
          (slice-f32-addr v.acc-x)
          (slice-f32-addr v.acc-y)
          (slice-f32-addr v.acc-z))]
      [seen : u64 (cast 0 : u64)]
      [ok : bool
        (and
          (= (body_soa.len (& bs)) 1025)
          (= (body_soa.capacity (& bs)) 2048)
          (= (body_soa.get (& bs) 1024).acc.z 1032.0))]
      (set! i 0)
      (while (< i 9)
        (let
          [addr : u64 (array-ref addrs i)]
          [set-idx : u64 (bit-and (shr addr 6) (cast 63 : u64))]
          [bit : u64 (shl (cast 1 : u64) set-idx)]
          (when
            (!= (bit-and addr (cast 63 : u64)) (cast 0 : u64))
            (set! ok false))
          (when (!= (bit-and seen bit) (cast 0 : u64)) (set! ok false))
          (set! seen (bit-or seen bit)))
        (set! i (+ i 1)))
      ok)))

(define (check-edge-names) : bool
  (let
    [es : edge_soa.Soa (edge_soa.new)]
    (edge_soa.push!
      es
      (EdgeNames 1 2 3 4 5.0 6.0 7.0 (ViewLeaf 8.0) (LenLeaf 9)))
    (edge_soa.push!
      es
      (EdgeNames 11 12 13 14 15.0 16.0 17.0 (ViewLeaf 18.0) (LenLeaf 19)))
    (let
      [av (edge_soa.a-view-view-mut (&mut es))]
      (set! (array-ref av 1) 88.0))
    (let
      [v : (edge_soa.Views es) (edge_soa.views (& es))]
      (and
        (= (edge_soa.len (& es)) 2)
        (= (array-ref (edge_soa.len-view (& es)) 0) 1)
        (= (array-ref (edge_soa.cap-view (& es)) 0) 2)
        (= (array-ref (edge_soa.capacity-view (& es)) 0) 3)
        (= (array-ref (edge_soa.backing-view (& es)) 0) 4)
        (= (array-ref (edge_soa.x-view (& es)) 0) 5.0)
        (= (array-ref (edge_soa.x-view-view (& es)) 0) 6.0)
        (= (array-ref (edge_soa.x-view-mut-view (& es)) 0) 7.0)
        (= (array-ref (edge_soa.a-view-view (& es)) 1) 88.0)
        (= (array-ref (edge_soa.inner-len-view (& es)) 1) 19)
        (= (array-ref v.a-view 0) 8.0)
        (= (array-ref v.inner-len 0) 9)
        (= (edge_soa.get (& es) 1).a.view 88.0)))))

(define (make-v4 [base : f32]) : Vec4
  (Vec4 base (+ base 1.0) (+ base 2.0) (+ base 3.0)))

(define (make-m4 [base : f32]) : Mid4
  (Mid4
    (make-v4 base)
    (make-v4 (+ base 4.0))
    (make-v4 (+ base 8.0))
    (make-v4 (+ base 12.0))))

(define (make-deep [k : i64]) : Deep64
  (let
    [b : f32 (cast (* k 64) : f32)]
    (Deep64
      (make-m4 b)
      (make-m4 (+ b 16.0))
      (make-m4 (+ b 32.0))
      (make-m4 (+ b 48.0)))))

(define (make-arr64 [k : i64]) : ArrStruct64
  (let
    [r : ArrStruct64 (array-ref (make-array ArrStruct64 1) 0)]
    [i : i64 0]
    (while (< i 16)
      (set! (array-ref r.items i) (make-v4 (cast (+ (* k 64) (* i 4)) : f32)))
      (set! i (+ i 1)))
    r))

(define (make-mat64 [k : i64]) : Mat64
  (let
    [r : Mat64 (array-ref (make-array Mat64 1) 0)]
    [i : i64 0]
    (while (< i 8)
      (let
        [j : i64 0]
        (while (< j 8)
          (set!
            (array-ref (array-ref r.grid i) j)
            (cast (+ (* k 64) (+ (* i 8) j)) : f32))
          (set! j (+ j 1))))
      (set! i (+ i 1)))
    r))

(define (check-64-shapes) : bool
  (let
    [ds : deep_soa.Soa (deep_soa.new)]
    [arr-tbl : arr_soa.Soa (arr_soa.new)]
    [ms : mat_soa.Soa (mat_soa.new)]
    [d-src : (Array Deep64 6) (make-array Deep64 6)]
    [d-dst : (Array Deep64 6) (make-array Deep64 6)]
    [a-src : (Array ArrStruct64 6) (make-array ArrStruct64 6)]
    [a-dst : (Array ArrStruct64 6) (make-array ArrStruct64 6)]
    [m-src : (Array Mat64 6) (make-array Mat64 6)]
    [m-dst : (Array Mat64 6) (make-array Mat64 6)]
    [i : i64 0]
    (while (< i 6)
      (deep_soa.push! ds (make-deep i))
      (arr_soa.push! arr-tbl (make-arr64 i))
      (mat_soa.push! ms (make-mat64 i))
      (set! (array-ref d-src i) (make-deep (+ i 10)))
      (set! (array-ref a-src i) (make-arr64 (+ i 10)))
      (set! (array-ref m-src i) (make-mat64 (+ i 10)))
      (set! i (+ i 1)))
    (deep_soa.set! ds 2 (make-deep 99))
    (arr_soa.set! arr-tbl 2 (make-arr64 99))
    (mat_soa.set! ms 2 (make-mat64 99))
    (let
      [ds2 : deep_soa.Soa (deep_soa.with-capacity 0)]
      [as2 : arr_soa.Soa (arr_soa.with-capacity 0)]
      [ms2 : mat_soa.Soa (mat_soa.with-capacity 0)]
      (deep_soa.extend-from-slice! ds2 (slice-view d-src 0 6))
      (deep_soa.copy-to-slice! (& ds2) (slice-mut-view d-dst 0 6))
      (arr_soa.extend-from-slice! as2 (slice-view a-src 0 6))
      (arr_soa.copy-to-slice! (& as2) (slice-mut-view a-dst 0 6))
      (mat_soa.extend-from-slice! ms2 (slice-view m-src 0 6))
      (mat_soa.copy-to-slice! (& ms2) (slice-mut-view m-dst 0 6))
      (and
        (= (deep_soa.capacity (& ds)) 8)
        (= (arr_soa.capacity (& arr-tbl)) 8)
        (= (mat_soa.capacity (& ms)) 8)
        (= (deep_soa.get (& ds) 2).m0.a.x (cast (* 99 64) : f32))
        (= (deep_soa.get (& ds) 2).m3.d.w (cast (+ (* 99 64) 63) : f32))
        (=
          (array-ref (arr_soa.get (& arr-tbl) 2).items 0).x
          (cast (* 99 64) : f32))
        (=
          (array-ref (arr_soa.get (& arr-tbl) 2).items 15).w
          (cast (+ (* 99 64) 63) : f32))
        (=
          (array-ref (array-ref (mat_soa.get (& ms) 2).grid 0) 0)
          (cast (* 99 64) : f32))
        (=
          (array-ref (array-ref (mat_soa.get (& ms) 2).grid 7) 7)
          (cast (+ (* 99 64) 63) : f32))
        (=
          (array-ref (deep_soa.m3-d-w-view (& ds)) 5)
          (cast (+ (* 5 64) 63) : f32))
        (=
          (array-ref (arr_soa.items-15-w-view (& arr-tbl)) 5)
          (cast (+ (* 5 64) 63) : f32))
        (=
          (array-ref (mat_soa.grid-7-7-view (& ms)) 5)
          (cast (+ (* 5 64) 63) : f32))
        (= (array-ref d-dst 5).m3.d.w (cast (+ (* 15 64) 63) : f32))
        (=
          (array-ref (array-ref a-dst 5).items 15).w
          (cast (+ (* 15 64) 63) : f32))
        (=
          (array-ref (array-ref (array-ref m-dst 5).grid 7) 7)
          (cast (+ (* 15 64) 63) : f32))))))

(define (main) : i64
  (if (and
    (check-particle)
    (check-rig)
    (check-wide-stagger)
    (check-edge-names)
    (check-64-shapes))
    42
    1))