;; The handle of a scoped arena stays in its scope, or is that of another arena.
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
  (let
    [here (arena.current)]
    (with-scratch (put (&mut kept) (hold here)))
    (+
      (alloc (& kept))
      (with-scratch
        (let
          [h (hold (arena.current))]
          [k (hold (arena.current))]
          (put (&mut k) h)
          (+ (with-arena z (alloc (& k))) (alloc (& h))))))))