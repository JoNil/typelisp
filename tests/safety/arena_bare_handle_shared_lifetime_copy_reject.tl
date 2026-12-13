;; A callee copies a lent handle from a `&` behind a `&mut` of the same lifetime
;; (#11558).
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (id [a : arena.Arena]) : arena.Arena
  a)

(define (copy-to [src : (& r Holder)] [dst : (&mut r Holder)]) : unit
  (set! dst.a src.a))

(define (main) : i64
  (let
    [o (arena.make)]
    [lent (Holder (id o) 1)]
    [kept (Holder (arena.make) 1)]
    (copy-to (& lent) (&mut kept))
    (arena.destroy-safe! o)
    (use kept.a)))