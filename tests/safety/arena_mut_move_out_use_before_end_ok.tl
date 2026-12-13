;; The moved value is used before its arena ends.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [t (steal (&mut h))]
    [n (string.string-length (string.append t "x"))]
    (arena.destroy-safe! o)
    n))