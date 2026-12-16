;; #11653: the cleanup function of a `with` keeps content of an arena.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define gs : String
  "")

(define (steal [s : (&mut HS)]) : unit
  (set! gs (replace! s.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    (with ([x (&mut h) steal]) unit)
    (arena.destroy-safe! o)
    (string.string-length (string.append gs "x"))))