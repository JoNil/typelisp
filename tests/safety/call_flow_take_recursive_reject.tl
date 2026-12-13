;; #11653: a recursive callee returns content of an arena.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (st2 [n : i64] [s : (&mut HS)]) : String
  (if (= n 0)
    (steal s)
    (st2 (- n 1) s)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [t (st2 2 (&mut h))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))