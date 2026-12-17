;; #11921: a handle the caller made outside the scratch body, handed in and stored, is no allocation of it.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [k : (&mut H)] [h : arena.Arena]) : unit
  (let
    [g h]
    (set! k.a g)))

(define (fill [k : (&mut H)] [a : arena.Arena]) : unit
  (put k a))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    [a2 (arena.make)]
    (with-scratch
      (begin
        (fill (&mut k) a2)
        unit))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))