;; A move between two values of one arena.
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
    [h (in-arena o (mkhs))]
    [k (in-arena o (mkhs))]
    (mv (&mut h) (&mut k))
    (let
      [n (string.string-length (& k.s))]
      (arena.destroy-safe! o)
      n)))