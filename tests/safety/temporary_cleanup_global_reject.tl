;; #11692: the cleanup of a borrowed temporary allocated in `o` stores its
;; string into a global, read after `o` ends; no scoped arena is active.
(import stdlib.arena)
(import stdlib.string)

(defstruct G
  (s String)
  (n i64))

(define gg : G
  (G "" 0))

(define (cls [s : String]) : unit
  (set! gg.s s))

(defstruct HC
  (:cleanup fin)
  (s String (:cleanup cls))
  (n i64))

(define (mkhc) : HC
  (HC (string.append "ab" "cd") 1))

(define (rd [h : (& HC)]) : i64
  h.n)

(define (look) : i64
  (string.string-length (string.append gg.s "x")))

(define (main) : i64
  (let
    [o (arena.make)]
    [n (rd (& (in-arena o (mkhc))))]
    (arena.destroy-safe! o)
    (string.string-length (string.append gg.s "x"))))