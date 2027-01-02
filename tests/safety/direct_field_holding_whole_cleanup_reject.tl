;; Moving a part out of a whole-only cleanup holding-struct temporary must
;; reject skipping its cleanup hook (E0211).
(define (free-cell [cell : (Box i64)]) : unit
  (let
    [_ (deref cell)]
    unit))

(defstruct WholeHolder
  (:lifetimes r)
  (:cleanup close-whole)
  (cell (Box i64) (:cleanup free-cell))
  (xs (& r (Slice i64))))

(define (bad [xs : (& (Slice i64))]) : i64
  (let
    [c : (Box i64) (WholeHolder (box 1) xs).cell]
    (free-cell c)
    0))

(define (main) : i64
  0)