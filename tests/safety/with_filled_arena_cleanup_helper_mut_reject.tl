;; A with binding filled through a &mut helper parameter cannot reach a cleanup that keeps it.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "x")

(define (keep [v : String]) : unit
  (set! saved v))

(define sink : (-> String unit)
  keep)

(defstruct Holder
  (t String))

(define (cl [h : Holder]) : unit
  (sink h.t))

(define (put! [dst : (&mut Holder)] [v : String]) : unit
  (set! dst.t v))

(define (fill [a : (& arena.Arena)]) : String
  (in-arena (deref a) (string.append "aaaaaaaa" "bbbbbbbb")))

(define (main) : i64
  (let
    [a (arena.make)]
    (with ([k (Holder "x") cl]) (put! (&mut k) (fill (& a))))
    (arena.destroy-safe! a))
  0)