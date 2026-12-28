;; SPMD SIMD parity for flattened nested SoA views (#12940 Part 1):
;; `foreach` over a nested `pos-x-view-mut` / `views-mut` column receives the
;; exact same contiguous AVX2 loop plan as a hand-written flat Slice view.
(import stdlib.soa)

(defstruct Vec3
  (x f32)
  (y f32)
  (z f32))

(defstruct Particle
  (pos Vec3)
  (mass f32))

(import (soa.soa Particle) as particle_soa)

(defstruct FlatParticle
  (pos-x f32)
  (pos-y f32)
  (pos-z f32)
  (mass f32))

(import (soa.soa FlatParticle) as flat_soa)

(define (advance-nested-view! [ps : (&mut p particle_soa.Soa)]) : unit
  (let
    [xs (particle_soa.pos-x-view-mut ps)]
    [count : i64 (length xs)]
    (foreach
      ([i : i64 0 count])
      (set! (array-ref xs i) (+ (array-ref xs i) 1.5)))))

(define (advance-nested-views! [fields : (particle_soa.ViewsMut m)]) : unit
  (let
    [xs fields.pos-x]
    [ms fields.mass]
    [count : i64 (length xs)]
    (foreach
      ([i : i64 0 count])
      (set! (array-ref xs i) (+ (array-ref xs i) (array-ref ms i))))))

(define (advance-flat-views! [fields : (flat_soa.ViewsMut m)]) : unit
  (let
    [xs fields.pos-x]
    [ms fields.mass]
    [count : i64 (length xs)]
    (foreach
      ([i : i64 0 count])
      (set! (array-ref xs i) (+ (array-ref xs i) (array-ref ms i))))))

(define (main) : i64
  (let
    [ps : particle_soa.Soa (particle_soa.new)]
    [fs : flat_soa.Soa (flat_soa.new)]
    [i : i64 0]
    [same : bool true]
    (while (< i 37)
      (let
        [f : f32 (cast i : f32)]
        (particle_soa.push! ps (Particle (Vec3 f 0.0 0.0) 2.5))
        (flat_soa.push! fs (FlatParticle (+ f 1.5) 0.0 0.0 2.5)))
      (set! i (+ i 1)))
    (advance-nested-view! (&mut ps))
    (advance-nested-views! (particle_soa.views-mut (&mut ps)))
    (advance-flat-views! (flat_soa.views-mut (&mut fs)))
    (set! i 0)
    (while (< i 37)
      (unless
        (= (particle_soa.get (& ps) i).pos.x (flat_soa.get (& fs) i).pos-x)
        (set! same false))
      (set! i (+ i 1)))
    (if (and same (= (particle_soa.get (& ps) 36).pos.x 40.0))
      42
      1)))