;; A function value is copied, not moved, out of the arena; its environment lives there.
(import stdlib.arena)
(import stdlib.string)

(defstruct FS
  (f (-> i64)))

(define (one) : i64
  1)

(define (mkf [n : i64]) : FS
  (FS
    (lambda ()
      (+ n 1))))

(define (mv [s : (&mut FS)] [d : (&mut FS)]) : unit
  (set! d.f s.f))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkf 41))]
    [k (FS one)]
    (mv (&mut h) (&mut k))
    (arena.destroy-safe! o)
    (k.f)))