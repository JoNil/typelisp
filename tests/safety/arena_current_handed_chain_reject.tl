;; #11921: a callee hands the active arena's handle to a helper that stores it
;; through `&mut`; that call counts as the callee's own store.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put [k : (&mut H)] [h : arena.Arena]) : unit
  (set! (deref k) (H h 1)))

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