;; #12789: the callback is chosen by an `if`.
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

(define (nop) : unit
  unit)

(define (feed [a : (& arena.Arena)] [h : (& Handlers)]) : unit
  (in-arena
    (deref a)
    (run
      (if (= h.n 1)
        h.on-line
        nop))))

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