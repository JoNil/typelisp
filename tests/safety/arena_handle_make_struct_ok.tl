;; #11921: an `arena.make` handle packed in one struct argument with the `&mut` it is stored through.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(defstruct P
  (:lifetimes r)
  (k (&mut r H))
  (a arena.Arena))

(define (put [p : (P r)]) : unit
  (set! (deref p.k) (H p.a 1)))

(define (cur [k : (&mut H)]) : unit
  (put (P k (arena.make))))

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