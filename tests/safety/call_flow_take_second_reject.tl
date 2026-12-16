;; #11653: a callee moves content of an arena into another argument.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mv [s : (&mut HS)] [d : (&mut HS)]) : unit
  (set! d.s (replace! s.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [d (HS "" 0)]
    (mv (&mut h) (&mut d))
    (arena.destroy-safe! o)
    (string.string-length (string.append d.s "x"))))