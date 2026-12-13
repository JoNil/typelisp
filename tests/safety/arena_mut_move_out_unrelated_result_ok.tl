;; A result that can hold no part of the storage stays plain.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (pop [v : (&mut HS)]) : (Tuple i64 i64)
  (tuple v.n 2))

(define (main) : i64
  (let
    [o (arena.make)]
    [v (in-arena o (mkhs))]
    [t (pop (&mut v))]
    (arena.destroy-safe! o)
    (tuple-ref t 0)))