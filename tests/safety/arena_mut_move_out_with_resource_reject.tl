;; A `with` owner allocated in the arena lends its storage.
(import stdlib.arena)
(import stdlib.string)

(define (close-n [n : i64]) : unit
  unit)

(defstruct HS
  (:cleanup fin)
  (s String)
  (n i64 (:cleanup close-n)))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [t (with ([s (in-arena o (mkhs)) fin]) (steal (&mut s)))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))