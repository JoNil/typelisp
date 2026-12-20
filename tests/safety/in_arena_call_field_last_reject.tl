(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (& a Wrapped)]
  [arg : (& v str)]) : (in owner (Array String 2))
  (in-arena
    scratch
    (let
      [t w.text]
      (array (string.copy arg) t))))

(define (main) : i64
  0)