;; A new box is filled from outside.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))
(define gb : (Box String)
  (box "x"))

(define (mk) : (Box String)
  (box "y"))

(define (job) : unit
  (let
    [o (string.append "aaaaaaaa" "bbbbbbbb")]
    (in-arena
      home
      (let
        [s (mk)]
        (set! (deref s) o)
        (set! gb s)))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? (deref gb) "aaaaaaaabbbbbbbb")
        42
        7))))