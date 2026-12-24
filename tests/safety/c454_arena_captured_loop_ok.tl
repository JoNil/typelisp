;; `c454_arena_captured_loop_reject` with the handle in a global.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (job) : unit
  (for [x (array 1 2)]
    (let
      [f
        (lambda () : unit
          (in-arena home (keep)))]
      (f))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))