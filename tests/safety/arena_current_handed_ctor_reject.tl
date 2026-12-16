;; #11921: a callee builds a value of the active arena's handle and a `&mut`
;; that a one-argument helper stores through; the constructor counts as the
;; callee's own store, as a function call would.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(defstruct P
  (:lifetimes r)
  (k (&mut r H))
  (a arena.Arena))

(define (put [p : (P p)]) : unit
  (set! (deref p.k) (H p.a 1)))

(define (cur [k : (&mut H)]) : unit
  (put (P k (arena.current))))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    (with-scratch
      (begin
        (cur (&mut k))
        unit))
    (string.string-length (in-arena k.a (string.append "ab" "cd")))))