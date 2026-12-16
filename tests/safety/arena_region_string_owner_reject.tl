;; #11921: an owner's region-tagged string handed to a stdlib call is still followed to the owner's end.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (fill [d : (&mut HS)] [a : (& x (arena.Arena r))]) : unit
  (let
    [t (in-arena (deref a) (string.append "ab" "cd"))]
    (string.string-length (& t))
    (set! d.s t)))

(define (main) : i64
  (let
    [o (arena.make)]
    [k (HS "" 0)]
    (fill (&mut k) (& o))
    (arena.destroy-safe! o)
    (string.string-length k.s)))