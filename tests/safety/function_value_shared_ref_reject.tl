;; #11691: a function value copied out through a shared reference to a tuple
;; holding an arena value keeps that arena.
(import stdlib.arena)

(defstruct FS
  (f (-> i64)))

(define (mkf [a : i64] [b : i64] [c : i64]) : FS
  (FS
    (lambda () : i64
      (+ a (+ b c)))))

(define (main) : i64
  (let
    [o (arena.make)]
    [x (tuple (in-arena o (mkf 1 2 3)) 1)]
    [r (& x)]
    [g (tuple-ref r 0).f]
    (arena.destroy-safe! o)
    (g)))