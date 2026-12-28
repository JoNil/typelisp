;; A callee fills a new local through `&mut`.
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

(define (mk) : J
  (J (string.append "q" "q") 1))

(define gj : J
  (J "x" 1))

(define (fill [d : (&mut J)] [s : String]) : unit
  (set! d.s s))

(define (job) : unit
  (let
    [o (string.append "aaaaaaaa" "bbbbbbbb")]
    (in-arena
      home
      (let
        [s (mk)]
        (fill (&mut s) o)
        (set! gj s)))))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? gj.s "aaaaaaaabbbbbbbb")
        42
        7))))