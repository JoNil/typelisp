;; An early try exit in a helper runs the with cleanup on a body-filled arena value, so a keeping cleanup is rejected.
(import stdlib.arena)
(import stdlib.string)

(defenum Res
  (Ok i64)
  (Err i64))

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

(define (fail) : Res
  (Err 1))

(define (work [a : (& arena.Arena)]) : Res
  (with
    ([k "x" cl])
    (set! k (fill a))
    (let
      [_ (try (fail))]
      unit))
  (Ok 0))

(define (main) : i64
  (let
    [a (arena.make)]
    (let
      [_ (work (& a))]
      unit)
    (arena.destroy-safe! a))
  0)