;; Two parameters share a lifetime and one argument points into an arena: a `&mut` into an arena converts to no other lifetime, even for a scalar result.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (sum [a : (&mut r HS)] [b : (&mut r HS)]) : i64
  (+ a.n b.n))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [k (HS "" 1)]
    [t (sum (&mut h) (&mut k))]
    (arena.destroy-safe! o)
    t))