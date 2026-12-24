;; A new local that a callee fills through `&mut` may hold what the callee was given.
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

(define (job) : unit
  (in-arena
    home
    (let
      [j (J (string.append "aaaaaaaa" "bbbbbbbb") 1)]
      (fill (&mut j))
      (set! gj j))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? gj.s "aaaaaaaabbbbbbbb")
        42
        7))))