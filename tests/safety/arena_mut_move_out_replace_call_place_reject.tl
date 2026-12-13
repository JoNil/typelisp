;; `replace!` through a `&mut` a call returned.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (use [s : String]) : i64
  (string.string-length (string.append s "x")))

(define (put [s : (&mut HS)] [d : (&mut HS)]) : unit
  (set! s.s (string.append "in" "to")))

(define (id [s : (&mut HS)]) : (&mut HS)
  s)

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [t (replace! (id (&mut h)).s "")]
    (arena.destroy-safe! o)
    (use t)))