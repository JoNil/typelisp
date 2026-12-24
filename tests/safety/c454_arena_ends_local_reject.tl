;; #12789: the callback is held in a local.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (run [f : (-> unit)]) : unit
  (f))

(defstruct Handlers
  (on-line (-> unit))
  (n i64))

(define (feed [a : (& arena.Arena)] [h : (& Handlers)]) : unit
  (in-arena
    (deref a)
    (let
      [f h.on-line]
      (run f))))

(define (main) : i64
  (let
    [a (arena.make)]
    [h (Handlers keep 1)]
    (feed (& a) (& h))
    (arena.destroy-safe! a))
  (let
    [b (arena.make)]
    (in-arena
      b
      (let
        [t (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (string.string=? saved "aaaaaaaabbbbbbbb")
          42
          7)))))