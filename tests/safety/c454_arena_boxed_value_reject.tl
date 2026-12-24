;; A boxed value is a place of no known type to the scan.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (put [k : (Box String)]) : unit
  (in-arena home (set! saved (string.copy (& (deref k))))))

(define (job) : unit
  (put (box (string.append "aaaaaaaa" "bbbbbbbb"))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))