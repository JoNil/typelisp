;; #11692: under with-arena the cleanup's store into a global is a callee store.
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
  (begin
    (with-arena
      z
      (begin
        (rd (& (mkhc)))
        unit))
    (look)))