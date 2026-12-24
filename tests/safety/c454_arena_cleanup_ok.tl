;; `c454_arena_cleanup_reject` with the handle in a global.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (log-close [fd : i64]) : unit
  (in-arena home (keep)))

(defstruct File
  (:cleanup drop-file)
  (fd i64 (:cleanup log-close)))

(define (job) : unit
  (with ([f (File 1) drop-file]) unit))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))