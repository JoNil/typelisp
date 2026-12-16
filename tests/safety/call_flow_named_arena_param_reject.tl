;; #11921: an `(in r String)` parameter stored through a bare `&mut`, then the
;; arena destroyed and the field read.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (put [a : (& x (arena.Arena r))] [d : (&mut HS)] [s : (in r String)]) : unit
  (set! d.s s))

(define (mk [a : (& x (arena.Arena r))]) : (in r String)
  (in-arena (deref a) (string.append "ab" "cd")))

(define (main) : i64
  (let
    [o (arena.make)]
    [k (HS "" 0)]
    (put (& o) (&mut k) (in-arena o (string.append "ab" "cd")))
    (arena.destroy-safe! o)
    (string.string-length k.s)))