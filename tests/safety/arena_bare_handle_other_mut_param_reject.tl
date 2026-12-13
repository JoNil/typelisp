;; Two `&mut` parameters of one lifetime: the call that lends a handle behind one
;; of them is rejected, since the callee stores it behind the other (#11558).
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (id [a : arena.Arena]) : arena.Arena
  a)

(define (cross-mut [dst : (&mut r Holder)] [src : (&mut r Holder)]) : unit
  (set! dst.a src.a))

(define (main) : i64
  (let
    [o (arena.make)]
    [lent (Holder (id o) 1)]
    [kept (Holder (arena.make) 2)]
    (cross-mut (&mut kept) (&mut lent))
    (arena.destroy-safe! o)
    (use kept.a)))