;; #12852, 4: the storing function is called through `defdispatch`.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define warm : String
  (string.append "q" "q"))

(define (save-scalar) : unit
  (in-arena (arena.current) (keep)))

(defdispatch save (scalar save-scalar))

(define (job) : unit
  (save))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))