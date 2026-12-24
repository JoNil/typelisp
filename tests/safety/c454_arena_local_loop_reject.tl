;; A local bound to a global's handle changes after its use, in a loop.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (job) : unit
  (let
    [h home]
    [i 0]
    (while (< i 2)
      (in-arena h (keep))
      (set! h (arena.current))
      (set! i (+ i 1)))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))