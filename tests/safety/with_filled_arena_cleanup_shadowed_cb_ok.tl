;; Inner let, with, match, and lambda bindings that shadow a with callback resource do not mutate the outer binding.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(define (keep [s : String]) : unit
  (set! saved s))

(define (nop [_s : String]) : unit
  unit)

(define (nop-clean [_f : (-> String unit)]) : unit
  unit)

(define (run-with [f : (-> String unit)]) : unit
  (f (string.append "aaaaaaaa" "bbbbbbbb")))

(defenum MaybeCb
  (SomeCb (-> String unit))
  (NoCb))

(define (work [a : (& arena.Arena)]) : unit
  (in-arena
    (deref a)
    (with
      ([k nop run-with])
      (let
        [k nop]
        (let
          [_ k]
          (set! k keep)
          (let
            [_ k]
            unit)))
      (with ([k nop nop-clean]) (set! k keep))
      (match (MaybeCb.SomeCb nop)
        [(SomeCb k)
          (let
            [_ k]
            (set! k keep)
            (let
              [_ k]
              unit))]
        [(NoCb) unit])
      (let
        [f
          (lambda ([k : (-> String unit)]) : unit
            (let
              [_ k]
              (set! k keep)
              (let
                [_ k]
                unit)))]
        (f nop)))))

(define (main) : i64
  (let
    [a (arena.make)]
    (work (& a))
    (arena.destroy-safe! a))
  (keep "ok")
  (if (string.string=? (& saved) "ok")
    42
    1))