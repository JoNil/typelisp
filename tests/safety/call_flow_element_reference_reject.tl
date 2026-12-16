;; #11693: the same through a local reference.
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
    [x (array (in-arena o (HS (string.append "ab" "cd") 1)))]
    [r (&mut (array-ref x 0))]
    [t (tk r)]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))