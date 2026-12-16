;; #11693: so does what it takes out of an arena value in a local array.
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
    [x (array (in-arena o (mk)))]
    [t (take (&mut (array-ref x 0)))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))