;; `replace!` through a local `&mut` keeps the arena, with no call.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : String]) : i64
  (string.string-length (string.append s "x")))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [m (&mut h)]
    [t : String (replace! m.s "")]
    (arena.destroy-safe! o)
    (use t)))