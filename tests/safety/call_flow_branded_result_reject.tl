;; #11653: `open` takes a string out of a struct its parameter's type says is of
;; `p`, and returns it as a plain String; it is of `o`.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (take [from : (&mut HS)]) : String
  (replace! from.s ""))

(define (open [_a : (& x (arena.Arena r))] [from : (in r HS)]) : String
  (take (&mut from)))

(define (main) : i64
  (let
    [o (arena.make)]
    [p (arena.make)]
    [s (open (& p) (in-arena o (HS (string.append "ab" "cd") 1)))]
    (arena.destroy-safe! o)
    (arena.destroy-safe! p)
    (string.string-length s)))