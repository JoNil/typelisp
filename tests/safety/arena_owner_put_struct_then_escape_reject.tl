;; #12967: escaping a local `arena.make` handle inside a struct into a global
;; rejects a subsequent `with-escape` over that local owner.
(import stdlib.arena)
(import stdlib.string)

(defstruct Jar
  (h arena.Arena)
  (n i64))

(define saved : String
  "")
(define gj : Jar
  (Jar (arena.make) 1))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (h) : unit
  (in-arena gj.h (keep)))

(define (put [j : Jar]) : unit
  (set! gj j))

(define (go) : unit
  (let
    [a (arena.make)]
    (put (Jar a 1))
    (with-escape a (h))))

(define (main) : i64
  (go)
  (string.string-length (& saved)))