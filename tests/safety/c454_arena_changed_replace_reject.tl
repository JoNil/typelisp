;; `replace!` puts a value from outside into a new local.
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
    [o (string.append "aaaaaaaa" "bbbbbbbb")]
    (in-arena
      home
      (let
        [s (string.append "q" "q")]
        (let
          [p (replace! s o)]
          (set! saved s))))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))