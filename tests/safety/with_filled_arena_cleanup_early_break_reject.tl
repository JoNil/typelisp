;; An early break runs the with cleanup on a body-filled arena value, so a keeping cleanup is rejected.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(define (keep [v : String]) : unit
  (set! saved v))

(define sink : (-> String unit)
  keep)

(define (cl [t : String]) : unit
  (sink t))

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (main) : i64
  (let
    [a (arena.make)]
    (let
      [i 0]
      (while (< i 1)
        (with ([k "x" cl]) (set! k (fill (& a))) (break))))
    (arena.destroy-safe! a))
  0)