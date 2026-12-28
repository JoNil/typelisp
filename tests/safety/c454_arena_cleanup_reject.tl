;; #12852, 5: the storing function is the cleanup of a field.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (log-close [fd : i64]) : unit
  (in-arena (arena.current) (keep)))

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