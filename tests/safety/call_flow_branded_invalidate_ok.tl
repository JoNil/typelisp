;; #11653: twin of `call_flow_branded_invalidate_reject`: the call keeps a copy.
(import stdlib.arena)
(import stdlib.string)

(define kept : String
  "")

(define (end
  [gone : (arena.Arena q) (:invalidate q)]
  [_a : (& x (arena.Arena r))]
  [s : (in r String)]) : unit
  (begin
    (set! kept (string.copy s))
    (arena.destroy-safe! gone)))

(define (main) : i64
  (let
    [gone (arena.make)]
    [o (arena.make)]
    [phase (arena.phase o)]
    (end gone (& o) (in-arena o (string.append "ab" "cd")))
    (arena.rewind-safe! phase)
    (string.string-length kept)))