;; #11653: twin of `call_flow_branded_result_reject`: `open` returns a copy.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (take [from : (&mut HS)]) : String
  (replace! from.s ""))

(define (open [_a : (& x (arena.Arena r))] [from : (in r HS)]) : String
  (string.copy from.s))

(define (main) : i64
  (let
    [o (arena.make)]
    [p (arena.make)]
    [s (open (& p) (in-arena o (HS (string.append "ab" "cd") 1)))]
    (arena.destroy-safe! o)
    (arena.destroy-safe! p)
    (string.string-length s)))