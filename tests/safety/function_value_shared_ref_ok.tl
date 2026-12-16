;; #11691: a function value copied through a shared reference may be called
;; while its arena lives.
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
    [x (tuple (in-arena o (mkf 1 2 3)) 1)]
    [r (& x)]
    [g (tuple-ref r 0).f]
    [h (pick (& (in-arena o (mkf 4 5 6))))]
    [n (+ (g) (h))]
    (arena.destroy-safe! o)
    (- n 21)))