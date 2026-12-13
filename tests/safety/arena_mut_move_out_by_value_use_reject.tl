;; The moved value names its arena, so it may not be passed by value to a plain parameter, even before the arena ends (SPEC 3.9).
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
    [t (steal (&mut h))]
    [n (use t)]
    (arena.destroy-safe! o)
    n))