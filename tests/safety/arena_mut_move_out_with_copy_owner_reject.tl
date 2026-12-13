;; A `with` owner that holds a function value is copied into the call, not moved.
(import stdlib.arena)
(import stdlib.string)

(defstruct F
  (f (-> i64)))

(define (mkf [a : i64] [b : i64] [c : i64]) : F
  (F
    (lambda () : i64
      (+ a (+ b c)))))

(define gf : F
  (F
    (lambda () : i64
      1)))

(define (closef [h : F]) : unit
  unit)

(define (keep [h : F]) : unit
  (set! gf.f h.f))

(define (main) : i64
  (let
    [o (arena.make)]
    (with ([h (in-arena o (mkf 1 2 3)) closef]) (keep h))
    (arena.destroy-safe! o)
    (gf.f)))