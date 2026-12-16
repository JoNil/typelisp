;; #11691: the same through a slice view of an arena array.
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
    [xs (in-arena o (array (mkf 1 2 3) (mkf 4 5 6)))]
    [s (slice-view (& xs) 0 2)]
    [g (array-ref s 1).f]
    (arena.destroy-safe! o)
    (g)))