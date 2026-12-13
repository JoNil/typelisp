;; A bare parameter passed under a named brand is still lent: the callee that owns
;; a branded argument may not keep it (#11558).
(import stdlib.arena)
(import stdlib.string)

(define saved : arena.Arena
  (arena.make))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (keep [a : (arena.Arena r)]) : unit
  (set! saved a))

(define (lend [a : arena.Arena]) : unit
  (keep a))

(define (main) : i64
  (let
    [o (arena.make)]
    (lend o)
    (arena.destroy-safe! o)
    (use saved)))