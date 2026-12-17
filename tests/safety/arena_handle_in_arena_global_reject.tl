;; #11921: a callee stores `arena.current` in a global inside `in-arena` over an owner destroyed later.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define gh : H
  (H (arena.make) 1))

(define (curg) : unit
  (set! gh (H (arena.current) 1)))

(define (main) : i64
  (let
    [o (arena.make)]
    (in-arena o (curg))
    (arena.destroy-safe! o)
    (string.string-length (in-arena gh.a (string.append "ab" "cd")))))