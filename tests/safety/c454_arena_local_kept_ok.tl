;; Locals bound to a global's handle that never change, and one that does and is not used for a store.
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

(define total : i64
  0)

(define (job) : unit
  (let
    [h home]
    [k h]
    (in-arena k (keep))
    (let
      [o (cur)]
      (set! o home)
      (set! total (in-arena o (string.string-length (string.append "a" "b")))))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))