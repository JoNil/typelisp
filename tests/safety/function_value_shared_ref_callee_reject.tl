;; #11691: a callee copies the function value out of a borrowed temporary
;; `(& (in-arena o ...))` and returns it.
(import stdlib.arena)

(defstruct FS
  (f (-> i64)))

(define (mkf [a : i64] [b : i64] [c : i64]) : FS
  (FS
    (lambda () : i64
      (+ a (+ b c)))))

(define (pick [r : (& FS)]) : (-> i64)
  r.f)

(define (main) : i64
  (let
    [o (arena.make)]
    [g (pick (& (in-arena o (mkf 1 2 3))))]
    (arena.destroy-safe! o)
    (g)))