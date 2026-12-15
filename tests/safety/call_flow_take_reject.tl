;; #11653: what a callee takes out through `&mut` belongs to the arena.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (mk) : HS
  (HS (string.append "ab" "cd") 1))

(define (take [m : (&mut HS)]) : String
  (replace! m.s ""))

(define (bump [m : (&mut HS)]) : unit
  (set! m.n (+ m.n 1)))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (mk))]
    [t (take (&mut h))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))