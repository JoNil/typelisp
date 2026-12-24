;; #12789: the handle is in a struct field too.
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

(defstruct Home
  (a arena.Arena)
  (n i64))

(define (feed [x : (& Home)] [h : (& Handlers)]) : unit
  (in-arena x.a (run h.on-line)))

(define (hold [a : arena.Arena]) : Home
  (Home a 1))

(define (main) : i64
  (let
    [a (arena.make)]
    [h (Handlers keep 1)]
    [x (hold a)]
    (feed (& x) (& h))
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