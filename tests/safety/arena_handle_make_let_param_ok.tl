;; #11921: a handle from `arena.make` is no allocation of the active arena, also through a `let` alias of a parameter.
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
  (put k (arena.make)))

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