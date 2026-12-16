;; #11653: a dispatched callee returns content of an arena.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (steal1 [s : (&mut HS)]) : String
  (replace! s.s ""))

(defdispatch steal (scalar steal1))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [t (steal (&mut h))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))