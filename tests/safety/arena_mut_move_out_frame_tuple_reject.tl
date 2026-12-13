;; A frame tuple holds the arena value.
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
    [b (tuple (in-arena o (mkhs)) 1)]
    [t (steal (&mut (tuple-ref b 0)))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))