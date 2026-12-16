;; #11692: a cleanup that stores a temporary allocated outside the arena that
;; ends stays accepted.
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
    [n (rd (& (mkhc)))]
    [s (in-arena o (string.append "e" "f"))]
    [m (string.string-length s)]
    (arena.destroy-safe! o)
    (- (+ n (+ m (look))) 8)))