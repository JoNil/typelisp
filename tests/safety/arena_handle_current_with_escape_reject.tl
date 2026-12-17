;; #11921: inside `with-escape` the `arena.current` handle counts as an allocation of the active arena too;
;; rejected though safe (SPEC 5.16): pass the `with-escape` arena itself.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (cur [k : (&mut H)]) : unit
  (set! (deref k) (H (arena.current) 1)))

(define (main) : i64
  (let
    [s (arena.make)]
    [k (H (arena.make) 0)]
    (with-escape
      s
      (begin
        (cur (&mut k))
        unit))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))