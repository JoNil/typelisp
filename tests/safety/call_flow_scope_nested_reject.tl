;; #11558: the handle of an outer scratch arena, stored into a global under an
;; inner one.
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
    (with-scratch
      (let
        [outer (arena.current)]
        (with-scratch (put (&mut kept) (hold outer)))))
    (alloc (& kept))))