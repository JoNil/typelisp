;; #11558: `unsafe` answers for what it stores itself, not for a safe function it
;; calls that keeps its argument.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (hold [a : arena.Arena]) : H
  (H a 1))

(define kept : H
  (hold (arena.make)))

(define (put [x : (&mut H)] [a : H]) : unit
  (set! x.a a.a))

(define (alloc [h : (& H)]) : i64
  (string.string-length (in-arena h.a (string.append "ab" "cd"))))

(define (keep [h : H]) : unit
  (set! kept h))

(define (main) : i64
  (let
    [o (arena.make)]
    (unsafe
      (keep (hold o)))
    (arena.destroy-safe! o)
    (alloc (& kept))))