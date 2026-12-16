;; #11692: the same with the temporary in a callee and the global read by
;; another function.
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

(define (sub [o : arena.Arena]) : i64
  (rd (& (in-arena o (mkhc)))))

(define (main) : i64
  (let
    [o (arena.make)]
    (sub o)
    (arena.destroy-safe! o)
    (look)))