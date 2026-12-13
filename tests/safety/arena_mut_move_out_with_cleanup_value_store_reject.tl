;; A `with` cleanup stores its by-value argument in a global.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct G
  (s String))

(define gg : G
  (G ""))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(define (fin [h : HS]) : unit
  (set! gg.s h.s))

(define (main) : i64
  (let
    [o (arena.make)]
    (with ([h (in-arena o (mkhs)) fin]) h.n)
    (arena.destroy-safe! o)
    (use (& gg.s))))