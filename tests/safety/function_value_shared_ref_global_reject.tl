;; #11691: a callee copies the function value through a shared reference into
;; a global, called after the arena ends.
(import stdlib.arena)

(defstruct FS
  (f (-> i64)))

(define (mkf [a : i64] [b : i64] [c : i64]) : FS
  (FS
    (lambda () : i64
      (+ a (+ b c)))))

(define g0 : (-> i64)
  (lambda () : i64
    0))

(define (grab [r : (& FS)]) : unit
  (set! g0 r.f))

(define (main) : i64
  (let
    [o (arena.make)]
    [x (tuple (in-arena o (mkf 1 2 3)) 1)]
    [r (& x)]
    (grab (& (tuple-ref r 0)))
    (arena.destroy-safe! o)
    (g0)))