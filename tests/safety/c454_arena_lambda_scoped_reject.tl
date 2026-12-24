;; #12796: the callee runs the lambda in a scope of its own.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define home : arena.Arena
  (arena.make))

(define (run [f : (-> unit)]) : unit
  (with-arena z (f)))

(define (go [h : (& arena.Arena)]) : unit
  (in-arena
    (deref h)
    (run
      (lambda () : unit
        (keep)))))

(define (job) : unit
  unit)

(define (main) : i64
  (go (& home))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))