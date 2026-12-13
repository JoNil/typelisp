;; A handle bound by a pattern over a reference keeps its lifetime (#11558).
(import stdlib.arena)
(import stdlib.string)

(defenum Slot
  (Empty)
  (Full arena.Arena))

(define saved : arena.Arena
  (arena.make))

(define (use [a : arena.Arena]) : i64
  (in-arena a (string.string-length (string.append "ab" "cd"))))

(define (stash [slot : (& Slot)]) : unit
  (match slot
    [(Full a) (set! saved a)]
    [(Empty) unit]))

(define (lend [a : arena.Arena]) : unit
  (let
    [slot (Full a)]
    (stash (& slot))))

(define (main) : i64
  (let
    [o (arena.make)]
    (lend o)
    (arena.destroy-safe! o)
    (use saved)))