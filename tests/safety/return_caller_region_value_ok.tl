;; A caller's reference and a copied number may leave the arena.
(define (pick [x : (& r i64)]) : (& r i64)
  (with-arena a (return x)))

(define (copy) : i64
  (with-arena a (return (deref (box 20)))))

(define (main) : i64
  (let
    [x : i64 22]
    (+ (deref (pick (& x))) (copy))))