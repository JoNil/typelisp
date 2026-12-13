;; A scalar result carries no arena region.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (bump [s : (&mut HS)]) : i64
  (begin
    (set! s.n (+ s.n 1))
    s.n))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [t (bump (&mut h))]
    (arena.destroy-safe! o)
    t))