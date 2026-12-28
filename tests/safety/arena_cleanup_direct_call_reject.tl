;; #12889: the generated cleanup function is called by name.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define home : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (closer [fd : i64]) : unit
  (keep))

(defstruct File
  (:cleanup drop-file)
  (fd i64 (:cleanup closer)))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (drop-file (File 1))))

(define (main) : i64
  (let
    [a (arena.make)]
    (feed (& a))
    (arena.destroy-safe! a))
  (with-arena
    z
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))