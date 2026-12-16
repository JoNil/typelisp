;; #11921: a callee stores the handle of the active arena through `&mut`; under
;; with-scratch that handle ends with the scope, so the call is rejected.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (cur [k : (&mut H)]) : unit
  (set! (deref k) (H (arena.current) 1)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))