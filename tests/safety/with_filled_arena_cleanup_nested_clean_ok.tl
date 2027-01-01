;; An inner with binding filled with arena content and dropped by a non-keeping cleanup does not taint an outer with binding.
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

(define (nop [_t : String]) : unit
  unit)

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (main) : i64
  (let
    [a (arena.make)]
    (with
      ([outer "safe" cl])
      (with ([inner "y" nop]) (set! inner (fill (& a)))))
    (arena.destroy-safe! a))
  (if (string.string=? (& saved) "safe")
    42
    1))