;; The result is an enum that holds the moved value.
(import stdlib.arena)
(import stdlib.string)

(define (use [s : String]) : i64
  (string.string-length (string.append s "x")))

(defenum Opt
  (Some String)
  (None))

(defstruct V
  (a (Tuple String String))
  (n i64))

(define (pop [v : (&mut V)]) : Opt
  (Some (replace! (tuple-ref v.a 0) "")))

(define (main) : i64
  (let
    [o (arena.make)]
    [v (in-arena o (V (tuple (string.append "ab" "cd") "") 1))]
    [t (pop (&mut v))]
    (arena.destroy-safe! o)
    (match t
      [(Some s) (use s)]
      [(None) 0])))