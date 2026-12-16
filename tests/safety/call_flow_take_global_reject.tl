;; #11653: a callee moves content of an arena into a global.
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
    (steal (&mut h))
    (arena.destroy-safe! o)
    (string.string-length (string.append gs "x"))))