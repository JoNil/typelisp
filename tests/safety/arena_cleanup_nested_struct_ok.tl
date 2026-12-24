;; Twin of `arena_cleanup_nested_struct_reject`: it stores what it allocates in a global's arena.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define home : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (closer [fd : i64]) : unit
  (in-arena home (keep)))

(defstruct File
  (:cleanup drop-file)
  (fd i64 (:cleanup closer)))

(defstruct Two
  (:cleanup drop-two)
  (f File (:owned))
  (n i64))

(define (feed [h : (& arena.Arena)]) : unit
  (in-arena (deref h) (with ([t (Two (File 1) 2) drop-two]) unit)))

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