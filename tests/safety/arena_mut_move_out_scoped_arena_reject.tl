;; The call runs under an unrelated `with-arena`.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    (with-arena
      z
      (let
        [t (steal (&mut h))]
        (arena.destroy-safe! o)
        (string.string-length (string.append t "x"))))))