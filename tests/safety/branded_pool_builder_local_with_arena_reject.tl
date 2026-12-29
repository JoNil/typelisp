;; Builder must reject returning a local with-arena allocation branded as (Pool r).
(import stdlib.arena)
(import stdlib.string)

(defstruct Pool
  (:lifetimes r)
  (last (in r String))
  (n i64))

(define (bad-mk [home : (arena.Arena r)]) : (Pool r)
  (with-arena tmp (Pool (string.append "a" "b") 0)))

(define (main) : i64
  0)