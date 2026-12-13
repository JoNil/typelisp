;; A callee stores a value moved out of arena storage behind another `&mut`.
(import stdlib.clone)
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
    [k (HS "" 1)]
    (mv (&mut h) (&mut k))
    (arena.destroy-safe! o)
    (string.string-length (string.append (clone.deep k.s) "x"))))