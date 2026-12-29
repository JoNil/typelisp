;; Builder must reject mixing two different arena brands r1 and r2.
(import stdlib.arena)
(import stdlib.string)

(defstruct Pool
  (:lifetimes r)
  (last (in r String))
  (n i64))

(define (bad-mk [h1 : (arena.Arena r1)] [h2 : (arena.Arena r2)]) : (Pool r1)
  (Pool (in-arena h2 (string.append "a" "b")) 0))

(define (main) : i64
  0)