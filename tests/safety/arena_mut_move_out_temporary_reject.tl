;; The borrowed place is a temporary holding an arena value.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (mk2 [a : (& (arena.Arena r))]) : (in r HS)
  (in-arena a (mkhs)))

(define (main) : i64
  (let
    [o (arena.make)]
    [t (steal (&mut (mk2 (& o))))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))