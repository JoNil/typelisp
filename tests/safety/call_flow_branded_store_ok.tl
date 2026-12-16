;; #11653: twin of `call_flow_branded_store_reject`: the struct is read before
;; either arena ends.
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
    (let
      [n : i64 (string.string-length to.s)]
      (arena.destroy-safe! o)
      (arena.destroy-safe! p)
      n)))