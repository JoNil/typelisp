;; A callee that takes nothing out may write both places.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (both [s : (&mut HS)] [d : (&mut HS)]) : unit
  (begin
    (set! s.n d.n)
    (set! d.n 2)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mkhs))]
    [k (mkhs)]
    (both (&mut h) (&mut k))
    (arena.destroy-safe! o)
    k.n))