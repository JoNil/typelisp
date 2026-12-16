;; #9256: `text` is allocated in a phase of `a`, the call binds `r` to arena `b`,
;; so `kept` names `b` alone. The rewind ends the phase's lender, which `kept`
;; holds whatever its brand.
(import stdlib.arena)
(import stdlib.string)

(define (keep [_o : (& x (arena.Arena r))] [t : (in r String)]) : (in r String)
  t)

(define (main) : i64
  (let
    [a (arena.make)]
    [b (arena.make)]
    [phase (arena.phase a)]
    [text (in-arena a (string.append "a" "b"))]
    [kept (keep (& b) text)]
    (begin
      (arena.rewind-safe! phase)
      (string.string-length kept))))