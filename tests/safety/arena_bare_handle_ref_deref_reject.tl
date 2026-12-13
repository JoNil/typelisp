;; A handle copied out of a reference keeps the reference's lifetime (#11558).
(import stdlib.arena)
(import stdlib.string)

(define saved : arena.Arena
  (arena.make))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (lend [a : (& arena.Arena)]) : unit
  (set! saved (deref a)))

(define (main) : i64
  (let
    [o : arena.Arena (arena.make)]
    (lend (& o))
    (arena.destroy-safe! o)
    (use saved)))