;; `c454_arena_changed_borrow_reject` where the callee fills another local.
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
    [t (mk)]
    (in-arena
      home
      (let
        [s (J (string.append "aaaaaaaa" "bbbbbbbb") 1)]
        (set! gj s)))
    (fill (&mut t) o)))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? gj.s "aaaaaaaabbbbbbbb")
        42
        7))))