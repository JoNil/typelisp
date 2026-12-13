;; Writing through a borrowed arena `Box`.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mkhs) : HS
  (HS (string.append "ab" "cd") 1))

(define (setb [b : (&mut (Box HS))]) : unit
  (set! (deref (deref b)).n 4))

(define (main) : i64
  (let
    [o (arena.make)]
    [b : (Box HS) (in-arena o (box (mkhs)))]
    (setb (&mut b))
    (let
      [n (deref b).n]
      (arena.destroy-safe! o)
      n)))