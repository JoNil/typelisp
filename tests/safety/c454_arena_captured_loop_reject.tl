;; #12852, 3: a lambda captured the handle from a loop variable.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (job) : unit
  (for [x (array (arena.current))]
    (let
      [f
        (lambda () : unit
          (in-arena x (keep)))]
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