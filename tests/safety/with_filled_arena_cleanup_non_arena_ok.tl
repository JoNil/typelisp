;; A with binding filled with non-arena content may reach a keeping cleanup while an unrelated arena ends.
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
      [_tmp (fill (& a))]
      (with ([k "x" cl]) (set! k (string.append "hello" "world"))))
    (arena.destroy-safe! a))
  (if (string.string=? (& saved) "helloworld")
    42
    1))