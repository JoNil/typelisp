;; `c454_arena_captured_parameter_reject` with the handle in a global.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (mk) : (-> unit)
  (lambda () : unit
    (in-arena home (keep))))

(define (job) : unit
  (let
    [f (mk)]
    (f)))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))