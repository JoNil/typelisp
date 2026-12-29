;; The index swaps the box, so `x` would name an element that `c` owns, and
;; writing it would change the variant `q` was matched from (#12891).
(defstruct H
  (k i64)
  (l i64)
  (p (Box i64)))

(defenum E
  (A i64 i64 i64)
  (B H))

(define (main) : i64
  (let
    [b : (Box (Array E 2))
      (box (array (E.B (H 1 1 (box 1))) (E.B (H 1 1 (box 1)))))]
    [c : (Box (Array E 2))
      (box (array (E.B (H 1 1 (box 1))) (E.B (H 1 1 (box 1)))))]
    (let
      [x
        (&mut
          (array-ref
            (deref b)
            (let
              [o b]
              (set! b c)
              (set! c o)
              1)))]
      (match (& (array-ref (deref c) 1))
        [(E.B q)
          (begin
            (set! (deref x) (E.A 4096 4096 4096))
            (deref q.p))]
        [(E.A _ _ _) 9]))))