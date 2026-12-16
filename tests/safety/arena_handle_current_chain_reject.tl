;; #11921: an `arena.current` handle handed down a call chain and stored there is followed to the call.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [k : (&mut H)] [h : arena.Arena]) : unit
  (set! k.a h))

(define (mid [k : (&mut H)] [h : arena.Arena]) : unit
  (put k h))

(define (cur [k : (&mut H)]) : unit
  (mid k (arena.current)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))