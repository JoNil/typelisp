;; #11558: a callee stores the handle of an arena through `&mut`.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(define (put [h : (&mut Holder)] [a : arena.Arena]) : unit
  (set! h.a a))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (Holder (arena.make) 0)]
    (put (&mut h) o)
    (arena.destroy-safe! o)
    (in-arena h.a (string.string-length (string.append "ab" "cd")))))