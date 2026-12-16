;; #11558: a callee stores the handle of an arena in a global struct.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define h : Holder
  (Holder (arena.make) 0))

(define (stash [a : arena.Arena]) : unit
  (set! h (Holder a 1)))

(define (main) : i64
  (let
    [o (arena.make)]
    (stash o)
    (arena.destroy-safe! o)
    (in-arena h.a (string.string-length (string.append "ab" "cd")))))