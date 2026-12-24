;; A harmless callback, run in the arena of a caller that ends it: chosen by an `if`.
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

(define (lit) : unit
  (set! saved "aaaaaaaabbbbbbbb"))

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
    [h (Handlers lit 1)]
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