(import stdlib.arena)

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (erase [f : (-> (in b (Box Big)) (Box Big))] [v : (in b (Box Big))]) : (Box
    Big)
  (f v))

(define (main) : i64
  (let
    [a1 (arena.make-atomic)]
    [b1 (in-arena a1 (box (Big 11 22 33 44)))]
    [f
      (lambda ([v : (in a1 (Box Big))]) : (in a1 (Box Big))
        v)]
    [u (erase f b1)]
    (arena.destroy-safe! a1)
    (+ (deref u).a (deref u).d)))