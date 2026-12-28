;; #12852, 3: a lambda captured the handle from a parameter.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (mk [p : (& arena.Arena)]) : (-> unit)
  (let
    [q (deref p)]
    (lambda () : unit
      (in-arena q (keep)))))

(define (job) : unit
  (let
    [f (mk (& (arena.current)))]
    (f)))

(define (main) : i64
  (with-arena z (job))
  (with-arena
    y
    (let
      [t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? saved "aaaaaaaabbbbbbbb")
        42
        7))))