;; #11653: a function value given to a callee returns content of an arena.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (ap [f : (-> (&mut HS) String)] [s : (&mut HS)]) : String
  (f s))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [t (ap steal (&mut h))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))