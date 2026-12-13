;; A bare arena parameter has an elided brand, so the value may not be returned.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : String]) : i64
  (string.string-length (string.append s "x")))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (leak [a : arena.Arena]) : String
  (let
    [h (in-arena a (mkhs))]
    (steal (&mut h))))

(define (main) : i64
  (let
    [o (arena.make)]
    [t (leak o)]
    (arena.destroy-safe! o)
    (use t)))