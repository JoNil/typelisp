;; A signature that names the region returns the moved value.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (stp [a : (& (arena.Arena r))] [s : (&mut r HS)]) : (in r String)
  (replace! s.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [t (stp (& o) (&mut h))]
    [n (string.string-length (& t))]
    (arena.destroy-safe! o)
    n))