;; #11921: an `arena.make` handle handed down a call chain and stored through `&mut` in a scratch body.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [k : (&mut H)] [h : arena.Arena]) : unit
  (let
    [g h]
    (set! k.a g)))

(define (mid [k : (&mut H)] [h : arena.Arena]) : unit
  (put k h))

(define (cur [k : (&mut H)]) : unit
  (mid k (arena.make)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))