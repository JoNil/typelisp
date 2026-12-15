;; #11693: a callee moves content out of an arena value in a temporary.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (tk [h : (&mut HS)]) : String
  (replace! h.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [t (tk (&mut (in-arena o (HS (string.append "ab" "cd") 1))))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))