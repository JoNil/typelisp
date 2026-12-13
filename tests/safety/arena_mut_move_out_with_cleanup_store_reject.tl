;; A `with` cleanup stores the moved value in a global.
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

(define (done [s : (&mut HS)]) : unit
  (set! gg.s (replace! s.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    (with ([m (&mut h) done]) m.n)
    (arena.destroy-safe! o)
    (string.string-length (string.append (& gg.s) "x"))))