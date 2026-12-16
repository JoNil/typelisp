;; #11693: a callee moves content out of an arena value in a tuple.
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
    [x (tuple (in-arena o (HS (string.append "ab" "cd") 1)) 1)]
    [t (tk (&mut (tuple-ref x 0)))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))