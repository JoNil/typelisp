;; #12889: the field cleanup runs in a callee of the function that selects the arena.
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

(define (use) : unit
  (with ([f (File 1) drop-file]) unit))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (use)))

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