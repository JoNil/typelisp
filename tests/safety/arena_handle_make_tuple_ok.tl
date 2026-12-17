;; #11921: an `arena.make` handle packed in one tuple argument with the `&mut` it is stored through.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [t : (Tuple (&mut H) arena.Arena)]) : unit
  (set! (deref (tuple-ref t 0)) (H (tuple-ref t 1) 1)))

(define (cur [k : (&mut H)]) : unit
  (put (tuple k (arena.make))))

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