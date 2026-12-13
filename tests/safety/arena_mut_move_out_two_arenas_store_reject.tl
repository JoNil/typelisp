;; A value moved from one arena into the storage of another.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (mv [s : (&mut HS)] [d : (&mut HS)]) : unit
  (set! d.s (replace! s.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [q (arena.make)]
    [h (in-arena o (mkhs))]
    [k (in-arena q (mkhs))]
    (mv (&mut h) (&mut k))
    (arena.destroy-safe! o)
    (string.string-length (string.append (& k.s) "x"))))