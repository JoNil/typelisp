;; A with binding filled in its body with arena content cannot reach a cleanup that keeps it via a function value (#13483).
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
    (with ([k "x" cl]) (set! k (fill (& a))))
    (arena.destroy-safe! a))
  (with-arena
    z
    (let
      [_t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? (& saved) "aaaaaaaabbbbbbbb")
        0
        (if (string.string=? (& saved) "x")
          1
          7)))))