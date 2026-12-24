;; `c454_arena_filled_local_reject` with the value built in a function of its own.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(defstruct J
  (s String)
  (n i64))

(define gj : J
  (J "x" 1))

(define (fill [j : (&mut J)]) : unit
  (set! j.n 2))

(define (build) : J
  (let
    [j (J (string.append "aaaaaaaa" "bbbbbbbb") 1)]
    (fill (&mut j))
    j))

(define (job) : unit
  (in-arena home (set! gj (build))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? gj.s "aaaaaaaabbbbbbbb")
        42
        7))))