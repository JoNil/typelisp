;; Mutating an outer with callback binding in the initializer before an inner binding shadows it must still reject.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(define (keep [s : String]) : unit
  (set! saved s))

(define (nop [_s : String]) : unit
  unit)

(define (run-with [f : (-> String unit)]) : unit
  (f (string.append "aaaaaaaa" "bbbbbbbb")))

(define (work [a : (& arena.Arena)]) : unit
  (in-arena
    (deref a)
    (with
      ([k nop run-with])
      (let
        [k
          (begin
            (set! k keep)
            nop)]
        (let
          [_ k]
          unit)))))

(define (main) : i64
  (let
    [a (arena.make)]
    (work (& a))
    (arena.destroy-safe! a))
  0)