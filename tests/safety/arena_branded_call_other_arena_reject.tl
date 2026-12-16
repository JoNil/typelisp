;; Typing lets a value of the earlier arena `a` flow into the brand the call
;; binds to `b`, so `kept` names `b` alone. The ownership graph ends it with `a`
;; by the arena's identity.
(import stdlib.arena)
(import stdlib.string)

(define (keep [_o : (& x (arena.Arena r))] [t : (in r String)]) : (in r String)
  t)

(define (main) : i64
  (let
    [a (arena.make)]
    [b (arena.make)]
    [text (in-arena a (string.append "a" "b"))]
    [kept (keep (& b) text)]
    (begin
      (arena.destroy-safe! a)
      (string.string-length kept))))