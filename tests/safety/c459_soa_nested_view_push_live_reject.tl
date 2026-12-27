(import stdlib.soa)

(defstruct Vec3
  (x f32)
  (y f32)
  (z f32))

(defstruct Particle
  (pos Vec3)
  (mass f32))

(import (soa.soa Particle) as particle_soa)

(define (main) : i64
  (let
    [particles : particle_soa.Soa (particle_soa.new)]
    [xs (particle_soa.pos-x-view (& particles))]
    (particle_soa.push! particles (Particle (Vec3 1.0 2.0 3.0) 4.0))
    (length xs)))