;; The callee is a function value.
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

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [f : (-> (&mut HS) String) steal]
    [t (f (&mut h))]
    (arena.destroy-safe! o)
    (use t)))