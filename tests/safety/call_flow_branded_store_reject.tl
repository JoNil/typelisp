;; #11653: the call binds `r` to arena `p`, but the string is of `o`, and `store`
;; leaves it in a struct whose type names neither.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define (store
  [_a : (& x (arena.Arena r))]
  [to : (&mut HS)]
  [s : (in r String)]) : unit
  (set! to.s s))

(define (main) : i64
  (let
    [o (arena.make)]
    [p (arena.make)]
    [to (HS "" 1)]
    (store (& p) (&mut to) (in-arena o (string.append "ab" "cd")))
    (arena.destroy-safe! o)
    (arena.destroy-safe! p)
    (string.string-length to.s)))