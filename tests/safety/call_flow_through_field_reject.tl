;; #11751: the same through a function in a field.
(import stdlib.arena)
(import stdlib.string)

(define (f [s : String]) : String
  s)

(defstruct K
  (f (-> String String)))

(define (lend [a : arena.Arena] [k : (& K)]) : String
  (k.f (in-arena a (string.append "x" "y"))))

(define (main) : i64
  (let
    [a (arena.make)]
    [k (K f)]
    [s (lend a (& k))]
    (arena.destroy-safe! a)
    (string.string-length (string.append s "x"))))