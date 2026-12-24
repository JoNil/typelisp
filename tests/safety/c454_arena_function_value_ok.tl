;; `c454_arena_function_value_reject` with the handle in a global.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (run [f : (-> unit)]) : unit
  (f))

(define (save) : unit
  (in-arena home (set! saved (string.append "aaaaaaaa" "bbbbbbbb"))))

(define (job) : unit
  (run save))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))