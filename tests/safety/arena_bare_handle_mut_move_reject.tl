;; A callee moves a lent handle out of a `&mut` argument into a global (#11558).
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define saved : arena.Arena
  (arena.make))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (steal [h : (&mut Holder)]) : unit
  (set! saved (replace! h.a (arena.make))))

(define (lend [a : arena.Arena]) : unit
  (let
    [h (Holder a 1)]
    (steal (&mut h))))

(define (main) : i64
  (let
    [o (arena.make)]
    (lend o)
    (arena.destroy-safe! o)
    (use saved)))