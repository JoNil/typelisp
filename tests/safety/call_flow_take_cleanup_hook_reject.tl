;; #11653: the declared cleanup of a temporary keeps one of its fields.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(defstruct G
  (s String))

(define gg : G
  (G ""))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(define (st [b : (&mut HS)] [a : (&mut HS)]) : unit
  (set! b.s (replace! a.s "")))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (stash [s : (&mut HS)]) : unit
  (set! gg.s (replace! s.s "")))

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

(define (main) : i64
  (let
    [o (arena.make)]
    [n (rd (& (in-arena o (mkhc))))]
    (arena.destroy-safe! o)
    (use (& gg.s))))