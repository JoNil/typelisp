;; #11558: the handle of a scoped arena, stored through `&mut` into a global.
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

(define (main) : i64
  (begin
    (with-scratch (put (&mut kept) (hold (arena.current))))
    (alloc (& kept))))