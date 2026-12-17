;; #11921: a handle parameter bound to a local and stored still holds the caller's `arena.current`.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [k : (&mut H)] [h : arena.Arena]) : unit
  (let
    [g h]
    (set! k.a g)))

(define (cur [k : (&mut H)]) : unit
  (put k (arena.current)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))