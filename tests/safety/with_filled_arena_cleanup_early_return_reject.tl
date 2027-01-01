;; An early return in a helper runs the with cleanup on a body-filled arena value, so a keeping cleanup is rejected.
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

(define (work [a : (& arena.Arena)]) : i64
  (with ([k "x" cl]) (set! k (fill a)) (return 1))
  0)

(define (main) : i64
  (let
    [a (arena.make)]
    (let
      [_ (work (& a))]
      unit)
    (arena.destroy-safe! a))
  0)