;; A callee stores a value moved out of arena storage in a global.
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

(define (st [s : (&mut HS)]) : unit
  (set! gg.s (replace! s.s "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    (st (&mut h))
    (arena.destroy-safe! o)
    (string.string-length (string.append (& gg.s) "x"))))