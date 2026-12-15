;; #11653: content of an `:invalidate` parameter's arena outlives its end.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (rel [o : (arena.Arena r) (:invalidate r)]) : i64
  (let
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [t (steal (&mut h))]
    (arena.destroy-safe! o)
    (string.string-length (string.append t "x"))))

(define (main) : i64
  (rel (arena.make)))