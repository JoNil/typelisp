;; A lambda captured the active arena's handle and is called inside an `in-arena` over a global's.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (cur) : arena.Arena
  (arena.current))

(define (job) : unit
  (let
    [o (cur)]
    (in-arena
      home
      (let
        [f
          (lambda () : unit
            (in-arena o (keep)))]
        (f)))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))